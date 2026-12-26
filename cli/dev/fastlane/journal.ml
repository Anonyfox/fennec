type t = { dir : string; events : string; errors : string; mutable next_id : int; mutable next_error_id : int }

let dir t = t.dir
let events_path ~dir = Filename.concat dir "events.jsonl"
let status_path ~dir = Filename.concat dir "status"
let marker_dir ~dir = Filename.concat dir "markers"
let cursor_path ~dir = Filename.concat dir "cursor"

(* The RUNTIME-ERROR stream lives in a SEPARATE file from [events.jsonl] on purpose: [events.jsonl] is
   the edit→verdict contract (mark/wait/hook read it), and a flood of async HTTP errors must never
   perturb that id sequence. Errors get their own id space + their own hook cursor. *)
let errors_path ~dir = Filename.concat dir "errors.jsonl"
let errors_cursor_path ~dir = Filename.concat dir "errors-cursor"

(* each session's pre-edit marks append {session, file} here; the supervisor's {!Ownership} ledger
   reads them to attribute a verdict's findings *)
let writes_path ~dir = Filename.concat dir "writes.jsonl"

let mkdir_p dir =
  let rec go d =
    if d = "" || d = "." || d = "/" || Sys.file_exists d then ()
    else (go (Filename.dirname d); try Unix.mkdir d 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ())
  in
  go dir

let sanitize s =
  let b = Bytes.of_string s in
  for i = 0 to Bytes.length b - 1 do
    let c = Bytes.get b i in
    let ok =
      match c with
      | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '-' | '_' | '.' -> true
      | _ -> false
    in
    if not ok then Bytes.set b i '-'
  done;
  Bytes.to_string b

let default_dir ~root =
  match Sys.getenv_opt "FENNEC_AGENT_DIR" with
  | Some d when d <> "" -> d
  | _ ->
    let state = Dirs.state () in
    let key = Digest.to_hex (Digest.string root) in
    Filename.concat (Filename.concat (Filename.concat state "fennec") "agent") (sanitize (Filename.basename root) ^ "-" ^ key)

let json_escape s =
  let b = Buffer.create (String.length s + 16) in
  Buffer.add_char b '"';
  String.iter
    (function
      | '"' -> Buffer.add_string b "\\\""
      | '\\' -> Buffer.add_string b "\\\\"
      | '\n' -> Buffer.add_string b "\\n"
      | '\r' -> Buffer.add_string b "\\r"
      | '\t' -> Buffer.add_string b "\\t"
      | c when Char.code c < 0x20 -> Buffer.add_string b (Printf.sprintf "\\u%04x" (Char.code c))
      | c -> Buffer.add_char b c)
    s;
  Buffer.add_char b '"';
  Buffer.contents b

let%test "json_escape quotes control characters" =
  json_escape "a\"b\\c\n" = "\"a\\\"b\\\\c\\n\""

let write_file path s = Out_channel.with_open_text path (fun oc -> output_string oc s)

let append_line path s =
  let oc = open_out_gen [ Open_creat; Open_text; Open_append ] 0o644 path in
  Fun.protect ~finally:(fun () -> close_out_noerr oc) (fun () -> output_string oc s; output_char oc '\n'; flush oc)

let start ?dir ?port ~root () =
  let dir = match dir with Some d when d <> "" -> d | _ -> default_dir ~root in
  mkdir_p dir;
  mkdir_p (marker_dir ~dir);
  let events = events_path ~dir in
  let errors = errors_path ~dir in
  let status = status_path ~dir in
  write_file events "";
  write_file errors "";
  write_file status
    (Printf.sprintf "pid=%d\nroot=%s\nevents=%s\nerrors=%s\nstarted_at=%.3f\n%s" (Unix.getpid ()) root events errors
       (Unix.gettimeofday ()) (match port with None -> "" | Some p -> Printf.sprintf "port=%d\n" p));
  write_file (cursor_path ~dir) "0\n";
  write_file (errors_cursor_path ~dir) "0\n";
  (* sessions are per dev run, like event ids: what they heard and wrote starts over *)
  write_file (writes_path ~dir) "";
  Dirs.remove_tree (Filename.concat dir "sessions");
  { dir; events; errors; next_id = 1; next_error_id = 1 }

let opt_field b name = function
  | None -> ()
  | Some v -> Buffer.add_string b ("," ^ name ^ ":" ^ json_escape v)

let emit t ~kind ?summary ?trigger ?ms ?(fields = []) ?(findings = []) () =
  let id = t.next_id in
  t.next_id <- id + 1;
  let b = Buffer.create 256 in
  Buffer.add_string b (Printf.sprintf "{\"id\":%d,\"time\":%.3f,\"kind\":%s" id (Unix.gettimeofday ()) (json_escape kind));
  opt_field b "\"summary\"" summary;
  (match trigger with
  | None | Some [] -> ()
  | Some xs ->
    Buffer.add_string b ",\"trigger\":[";
    List.iteri (fun i x -> if i > 0 then Buffer.add_char b ','; Buffer.add_string b (json_escape x)) xs;
    Buffer.add_char b ']');
  (match ms with None -> () | Some None -> () | Some (Some m) -> Buffer.add_string b (Printf.sprintf ",\"ms\":%.0f" m));
  List.iter (fun (k, v) -> Buffer.add_char b ','; Buffer.add_string b (json_escape k); Buffer.add_char b ':'; Buffer.add_string b (json_escape v)) fields;
  if findings <> [] then Buffer.add_string b (",\"findings\":" ^ Finding.to_json findings);
  Buffer.add_char b '}';
  append_line t.events (Buffer.contents b)

(* append one finished-but-FAILED request to the separate error stream (see {!errors_path}). Called by
   the dev supervisor for each request that {!Paw.Access.is_error}; its own id space keeps the
   edit→verdict journal untouched. Effect-isolated upstream (the caller swallows any IO failure). *)
let emit_error t (a : Paw.Access.t) =
  let id = t.next_error_id in
  t.next_error_id <- id + 1;
  let b = Buffer.create 200 in
  Buffer.add_string b
    (Printf.sprintf "{\"id\":%d,\"time\":%.3f,\"status\":%d,\"method\":%s,\"path\":%s,\"dur_us\":%d" id
       (Unix.gettimeofday ()) a.status (json_escape a.meth) (json_escape a.path) a.dur_us);
  (match a.error with Some e -> Buffer.add_string b (",\"error\":" ^ json_escape e) | None -> ());
  (match a.ip with Some ip -> Buffer.add_string b (",\"ip\":" ^ json_escape ip) | None -> ());
  (match a.req_id with Some r -> Buffer.add_string b (",\"req_id\":" ^ json_escape r) | None -> ());
  Buffer.add_char b '}';
  append_line t.errors (Buffer.contents b)

(* first index of [needle] in [hay], or None — a local copy so this lib never depends back on the
   fennec_dev supervisor it plugs into. *)
let find_sub hay needle =
  let lh = String.length hay and ln = String.length needle in
  let rec go i = if ln = 0 then Some 0 else if i + ln > lh then None else if String.sub hay i ln = needle then Some i else go (i + 1) in
  go 0

let find_string_field line name =
  let needle = "\"" ^ name ^ "\":\"" in
  match find_sub line needle with
  | None -> None
  | Some i ->
    let start = i + String.length needle in
    let rec scan j escaped =
      if j >= String.length line then None
      else
        match (line.[j], escaped) with
        | '"', false -> Some (String.sub line start (j - start))
        | '\\', false -> scan (j + 1) true
        | _ -> scan (j + 1) false
    in
    scan start false

let find_int_field line name =
  let needle = "\"" ^ name ^ "\":" in
  match find_sub line needle with
  | None -> None
  | Some i ->
    let start = i + String.length needle in
    let rec skip_ws j =
      if j < String.length line && (line.[j] = ' ' || line.[j] = '\t') then skip_ws (j + 1) else j
    in
    let start = skip_ws start in
    let rec scan j =
      if j < String.length line && line.[j] >= '0' && line.[j] <= '9' then scan (j + 1) else j
    in
    let stop = scan start in
    if stop = start then None else int_of_string_opt (String.sub line start (stop - start))

let%test "find_int_field reads numeric fields" =
  find_int_field "{\"id\":42,\"kind\":\"reload\"}" "id" = Some 42

let unescape_json_string s =
  let b = Buffer.create (String.length s) in
  let rec go i =
    if i >= String.length s then ()
    else if s.[i] <> '\\' then (Buffer.add_char b s.[i]; go (i + 1))
    else if i + 1 >= String.length s then Buffer.add_char b '\\'
    else (
      (match s.[i + 1] with
      | 'n' -> Buffer.add_char b '\n'
      | 'r' -> Buffer.add_char b '\r'
      | 't' -> Buffer.add_char b '\t'
      | '"' -> Buffer.add_char b '"'
      | '\\' -> Buffer.add_char b '\\'
      | c -> Buffer.add_char b c);
      go (i + 2))
  in
  go 0;
  Buffer.contents b

(* ── project resolution: which journal does THIS edit's hook talk to? ─────────────────────────────
   The post-edit hook is ONE global, project-agnostic entry firing on every edit in every repo, so it
   must resolve the RIGHT project's journal — airtight across many projects, in parallel and over time.
   The journals are isolated by [default_dir]'s md5(root), so correct resolution IS isolation. *)

(* the fennec project root for [start]: the nearest ancestor (inclusive) holding a [dune-project], else
   [start] itself. Mirrors the dev server's own root notion, so a hook resolving from an edit's path
   lands on exactly the journal that server writes. *)
let project_root_of ~start =
  let rec go dir =
    if Sys.file_exists (Filename.concat dir "dune-project") then dir
    else
      let parent = Filename.dirname dir in
      if parent = dir then start else go parent
  in
  go start

(* ── harness payloads ──────────────────────────────────────────────────────────────────────────
   A hook's stdin is the HARNESS's JSON: formatted however it pleases (spacing, key order, nesting) and
   carrying arbitrary text (a Write's whole file content). So it is parsed, and a field is looked up
   STRUCTURALLY: the first [name] key in the tree with the wanted kind of value, the current level before
   deeper ones (a top-level [cwd] wins over a nested namesake). The shape-agnostic search is what lets one
   reader serve every adapter (Claude nests [file_path] under [tool_input]; Cline has no [cwd], only
   [workspaceRoots]). The string scanners above stay for the journal's OWN lines, which fennec writes. *)
let rec first_field name pick (j : Yojson.Safe.t) =
  match j with
  | `Assoc kvs -> (
    match List.find_map (fun (k, v) -> if k = name then pick v else None) kvs with
    | Some _ as found -> found
    | None -> List.find_map (fun (_, v) -> first_field name pick v) kvs)
  | `List xs -> List.find_map (first_field name pick) xs
  | _ -> None

let parse_payload input = try Some (Yojson.Safe.from_string input) with Yojson.Json_error _ -> None
let payload_field pick input name = Option.bind (parse_payload input) (first_field name pick)
let payload_string = payload_field (function `String s -> Some s | _ -> None)
let payload_int = payload_field (function `Int n -> Some n | `Intlit s -> int_of_string_opt s | _ -> None)

(* the first entry of an array field — Cline's project root is [workspaceRoots][0] *)
let payload_first_string = payload_field (function `List (`String s :: _) -> Some s | _ -> None)

(* Codex supplies the complete apply_patch command, with paths relative to its
   session cwd: the files it writes, absolute. Read only patch headers, never source text or shell
   arguments. [] for any other tool. *)
let codex_patch_files ~cwd input =
  let open Yojson.Safe.Util in
  try
    let event = Yojson.Safe.from_string input in
    if event |> member "tool_name" <> `String "apply_patch" then []
    else
      let patch = event |> member "tool_input" |> member "command" |> to_string in
      String.split_on_char '\n' patch |> List.filter_map (fun line ->
        ["*** Update File: "; "*** Add File: "; "*** Delete File: "; "*** Move to: "]
        |> List.find_map (fun prefix ->
          if not (String.starts_with ~prefix line) then None
          else
            let path = String.trim (String.sub line (String.length prefix) (String.length line - String.length prefix)) in
            if path = "" then None else Some (if Filename.is_relative path then Filename.concat cwd path else path)))
      |> List.sort_uniq String.compare
  with Yojson.Json_error _ | Type_error _ -> []

let codex_patch_root ~cwd input =
  match List.sort_uniq String.compare (List.map (fun p -> project_root_of ~start:(Filename.dirname p)) (codex_patch_files ~cwd input)) with
  | [ root ] -> Some root
  | _ -> None

(* Resolve the journal dir for a hook/mark invocation. Priority: an explicit [override] (--dir); else
   the EDITED FILE's project (its absolute [file_path] / [filePath] from the payload — robust to wherever
   the harness spawned the hook, and correct even across projects); else the session root from the
   payload ([cwd], or Cline's [workspaceRoots][0]); else the process cwd. [mark] and [hook] both call
   this, so a pre/post pair always lands on the same journal. *)
let resolve_dir ?override ~input () =
  match override with
  | Some d when d <> "" -> d
  | _ ->
    let abs_dir_of name =
      match payload_string input name with
      | Some f when not (Filename.is_relative f) -> Some (Filename.dirname f)
      | _ -> None
    in
    let from_file = match abs_dir_of "file_path" with Some d -> Some d | None -> abs_dir_of "filePath" in
    let from_cwd =
      match payload_string input "cwd" with Some c -> Some c | None -> payload_first_string input "workspaceRoots"
    in
    let cwd = Option.value from_cwd ~default:(Sys.getcwd ()) in
    let start = match from_file with
      | Some d -> d
      | None -> Option.value (codex_patch_root ~cwd input) ~default:cwd
    in
    (* canonicalise (resolve symlinks) so we agree with the dev server, whose root came from getcwd():
       e.g. an edit under /tmp/p (→ /private/tmp/p) must hash to the same journal key, not a sibling. *)
    let start = try Unix.realpath start with _ -> start in
    default_dir ~root:(project_root_of ~start)

let%test_unit "resolve_dir: explicit override wins" =
  Hunt_unit.check "override used verbatim"
    (resolve_dir ~override:"/x/agent" ~input:{|{"tool_input":{"file_path":"/a/b.ml"}}|} () = "/x/agent")

(* ── project resolution (the airtight-multi-project core) ── *)
let%fixture with_temp_project f =
  let proj = Filename.concat (Filename.get_temp_dir_name ()) (Printf.sprintf "fennec-proj-%d-%f" (Unix.getpid ()) (Unix.gettimeofday ())) in
  Fun.protect
    ~finally:(fun () -> Dirs.remove_tree proj)
    (fun () ->
      mkdir_p (Filename.concat proj "sub");
      write_file (Filename.concat proj "dune-project") "(lang dune 3.0)\n";
      f proj)

let%test_unit "resolve_dir: an absolute file_path lands on THAT file's project, not the cwd" =
  let chk = Hunt_unit.check in
  with_temp_project (fun proj ->
      (* cwd points at a DIFFERENT place — the file's project must win (cross-project correctness) *)
      let input = Printf.sprintf {|{"cwd":"/somewhere/else","tool_input":{"file_path":%S}}|} (Filename.concat proj "sub/f.ml") in
      chk "resolved to the edited file's project journal" (resolve_dir ~input () = default_dir ~root:(Unix.realpath proj)))

let%test_unit "resolve_dir: no file_path falls back to the payload cwd's project" =
  let chk = Hunt_unit.check in
  with_temp_project (fun proj ->
      let input = Printf.sprintf {|{"cwd":%S}|} (Filename.concat proj "sub") in
      chk "resolved via cwd to the project root" (resolve_dir ~input () = default_dir ~root:(Unix.realpath proj)))

let%test_unit "resolve_dir: a relative file_path is ignored in favour of the cwd" =
  let chk = Hunt_unit.check in
  with_temp_project (fun proj ->
      let input = Printf.sprintf {|{"cwd":%S,"tool_input":{"file_path":"sub/rel.ml"}}|} proj in
      chk "relative path skipped, cwd used" (resolve_dir ~input () = default_dir ~root:(Unix.realpath proj)))

let%test_unit "resolve_dir: two different projects resolve to two different journals (no cross-talk)" =
  let chk = Hunt_unit.check in
  with_temp_project (fun a ->
      with_temp_project (fun b ->
          let ia = Printf.sprintf {|{"tool_input":{"file_path":%S}}|} (Filename.concat a "sub/x.ml") in
          let ib = Printf.sprintf {|{"tool_input":{"file_path":%S}}|} (Filename.concat b "sub/y.ml") in
          chk "A resolves to A" (resolve_dir ~input:ia () = default_dir ~root:(Unix.realpath a));
          chk "B resolves to B" (resolve_dir ~input:ib () = default_dir ~root:(Unix.realpath b));
          chk "A and B are distinct journals" (resolve_dir ~input:ia () <> resolve_dir ~input:ib ())))

let%test_unit "resolve_dir: Cline-style filePath and workspaceRoots[0] resolve to the project (no cwd)" =
  let chk = Hunt_unit.check in
  with_temp_project (fun proj ->
      let want = default_dir ~root:(Unix.realpath proj) in
      let by_filepath = Printf.sprintf {|{"tool_input":{"filePath":%S}}|} (Filename.concat proj "sub/f.ml") in
      chk "camelCase filePath resolves" (resolve_dir ~input:by_filepath () = want);
      let by_ws = Printf.sprintf {|{"workspaceRoots":[%S,"/other/x"]}|} (Filename.concat proj "sub") in
      chk "workspaceRoots[0] resolves" (resolve_dir ~input:by_ws () = want))

let%test_unit "Codex patch paths resolve the nested app for both mark and verdict" =
  with_temp_project (fun proj ->
    let cwd = Filename.dirname proj in
    let path = Filename.concat (Filename.basename proj) "sub/card.ml" in
    let patch = "*** Begin Patch\n*** Update File: " ^ path ^ "\n@@\n-old\n+new\n*** End Patch" in
    let input = Yojson.Safe.to_string (`Assoc [
      "tool_name", `String "apply_patch"; "cwd", `String cwd;
      "tool_input", `Assoc ["command", `String patch]]) in
    Hunt_unit.check "uses the edited project's journal"
      (resolve_dir ~input () = default_dir ~root:(Unix.realpath proj)))

let summarize_event line =
  match find_string_field line "summary" with
  | Some s -> unescape_json_string s
  | None -> (
    match find_string_field line "kind" with
    | Some k -> unescape_json_string k
    | None -> line)

let%test "summary parser reads escaped summary" =
  summarize_event "{\"kind\":\"reload\",\"summary\":\"file \\\"x\\\" reloaded\"}" = "file \"x\" reloaded"

let event_id line = find_int_field line "id"
let event_kind line = find_string_field line "kind" |> Option.map unescape_json_string

(* ── runtime error stream: read + format (the inverse of {!emit_error}) ──────────────────────────
   Read by SEPARATE short-lived CLI processes (`fennec agent errors`, `fennec agent hook`), so these
   take [~dir] rather than the writer's [t] handle. *)

(* the stored error lines with id > [after], oldest-first *)
let read_error_lines_after ~dir ~after =
  let path = errors_path ~dir in
  if not (Sys.file_exists path) then []
  else
    In_channel.with_open_text path (fun ic ->
      let rec loop acc =
        match input_line ic with
        | line -> ( match event_id line with Some id when id > after -> loop (line :: acc) | _ -> loop acc)
        | exception End_of_file -> List.rev acc
      in
      loop [])

(* one stored error line → a terse human row: "500 POST /api  1.2ms · <error>" *)
let format_error_line line =
  let status = Option.value (find_int_field line "status") ~default:0 in
  let meth = Option.value (find_string_field line "method" |> Option.map unescape_json_string) ~default:"?" in
  let path = Option.value (find_string_field line "path" |> Option.map unescape_json_string) ~default:"?" in
  let dur =
    match find_int_field line "dur_us" with
    | Some us when us < 1000 -> Printf.sprintf "%dµs" us
    | Some us -> Printf.sprintf "%.1fms" (float_of_int us /. 1000.)
    | None -> ""
  in
  let err = match find_string_field line "error" with Some e -> " · " ^ unescape_json_string e | None -> "" in
  Printf.sprintf "%d %s %s  %s%s" status meth path dur err

let errors_cursor_after ~dir =
  let path = errors_cursor_path ~dir in
  if Sys.file_exists path then
    In_channel.with_open_text path In_channel.input_all |> String.trim |> int_of_string_opt |> Option.value ~default:0
  else 0

let set_errors_cursor ~dir id = write_file (errors_cursor_path ~dir) (string_of_int id ^ "\n")

(* a human listing for `fennec agent errors` — stateless (no cursor advance); paginate with [~after] *)
let errors_report ~dir ?(after = 0) () =
  match read_error_lines_after ~dir ~after with
  | [] -> "no runtime HTTP errors recorded\n"
  | lines -> String.concat "\n" (List.map format_error_line lines) ^ "\n"

let%fixture contains_ hay needle =
  let lh = String.length hay and ln = String.length needle in
  let rec go i = i + ln <= lh && (String.sub hay i ln = needle || go (i + 1)) in
  ln = 0 || go 0

let%fixture with_temp_agent f =
  let dir = Filename.concat (Filename.get_temp_dir_name ()) ("fennec-agent-test-" ^ string_of_int (Unix.getpid ()) ^ "-" ^ string_of_float (Unix.gettimeofday ())) in
  Fun.protect
    ~finally:(fun () -> Dirs.remove_tree dir)
    (fun () -> f dir)

(* ── runtime error stream ── *)
let%fixture err_access ?(status = 500) ?(error = Some "boom") ?(meth = "POST") path : Paw.Access.t =
  { ts = 0.; meth; path; status; dur_us = 1500; bytes = 0; ip = Some "127.0.0.1"; req_id = None; error;
    version = "HTTP/1.1"; host = ""; referer = None; user_agent = None }

let%test_unit "emit_error round-trips through errors_report" =
  let chk = Hunt_unit.check in
  with_temp_agent (fun dir ->
      let t = start ~dir ~root:"/tmp/fennec-agent-test" () in
      emit_error t (err_access ~status:500 ~error:(Some "kaboom") "/api/login");
      let r = errors_report ~dir () in
      chk "lists the status" (contains_ r "500");
      chk "lists the path" (contains_ r "/api/login");
      chk "lists the error message" (contains_ r "kaboom"))

let%test_unit "errors_report pages past ids already seen with ~after" =
  let chk = Hunt_unit.check in
  with_temp_agent (fun dir ->
      let t = start ~dir ~root:"/tmp/fennec-agent-test" () in
      emit_error t (err_access ~error:(Some "old-one") "/a");
      emit_error t (err_access ~error:(Some "new-one") "/b");
      let r = errors_report ~dir ~after:1 () in
      chk "shows the error after id 1" (contains_ r "new-one");
      chk "hides the one at id 1" (not (contains_ r "old-one")))

(* the note the post-tool hook appends so the agent passively sees async failures. Reads only what is
   NEW since the errors cursor, then ADVANCES the cursor (so each error is reported once), and caps the
   rows shown to keep the feedback terse. [""] when there is nothing new — existing hook output (and
   its tests) is then byte-identical. *)
let errors_note_for_hook ~dir =
  let after = errors_cursor_after ~dir in
  match read_error_lines_after ~dir ~after with
  | [] -> ""
  | lines ->
    let newest = List.fold_left (fun m l -> match event_id l with Some id -> max m id | None -> m) after lines in
    set_errors_cursor ~dir newest;
    let n = List.length lines in
    let cap = 5 in
    let shown = if n > cap then List.filteri (fun i _ -> i >= n - cap) lines else lines in
    let rows = String.concat "\n" (List.map (fun l -> "  " ^ format_error_line l) shown) in
    let more = if n > cap then Printf.sprintf "\n  (+%d more — `fennec agent errors`)" (n - cap) else "" in
    Printf.sprintf "\n%d runtime HTTP error(s) since your last check:\n%s%s\n" n rows more

let%test_unit "errors_note_for_hook reports once, then advances its own cursor" =
  let chk = Hunt_unit.check in
  with_temp_agent (fun dir ->
      let t = start ~dir ~root:"/tmp/fennec-agent-test" () in
      emit_error t (err_access ~error:(Some "first") "/a");
      let note1 = errors_note_for_hook ~dir in
      chk "first note shows the error" (contains_ note1 "first");
      chk "first note counts it" (contains_ note1 "1 runtime");
      chk "second note is empty (cursor advanced)" (errors_note_for_hook ~dir = "");
      emit_error t (err_access ~error:(Some "second") "/b");
      let note3 = errors_note_for_hook ~dir in
      chk "a new error past the cursor is reported" (contains_ note3 "second");
      chk "the old error is not replayed" (not (contains_ note3 "first")))

let latest_event_line ~dir =
  let events = events_path ~dir in
  if not (Sys.file_exists events) then None
  else
    In_channel.with_open_text events (fun ic ->
      let rec loop last =
        match input_line ic with
        | line -> loop (Some line)
        | exception End_of_file -> last
      in
      loop None)

let latest_id ~dir = match latest_event_line ~dir with None -> None | Some line -> event_id line

(* the event line with [id], if present *)
let event_line ~dir id =
  let events = events_path ~dir in
  if not (Sys.file_exists events) then None
  else
    In_channel.with_open_text events (fun ic ->
      let rec loop () = match input_line ic with line when event_id line = Some id -> Some line | _ -> loop () | exception End_of_file -> None in
      loop ())

(* the latest VERDICT line — not a "building" marker or a churn cycle no edit stands behind *)
let latest_verdict_line ~dir =
  let events = events_path ~dir in
  if not (Sys.file_exists events) then None
  else
    In_channel.with_open_text events (fun ic ->
      let rec loop last =
        match input_line ic with
        | line -> loop (match event_kind line with Some ("building" | "churn") -> last | _ -> Some line)
        | exception End_of_file -> last
      in
      loop None)

let first_event_after ~dir ~after =
  let events = events_path ~dir in
  if not (Sys.file_exists events) then None
  else
    In_channel.with_open_text events (fun ic ->
      let rec loop () =
        match input_line ic with
        | line -> (
          match event_id line with
          | Some id when id > after -> Some (id, summarize_event line)
          | _ -> loop ())
        | exception End_of_file -> None
      in
      loop ())

let find_status_field text name =
  let prefix = name ^ "=" in
  String.split_on_char '\n' text
  |> List.find_map (fun line ->
         if String.length line >= String.length prefix && String.sub line 0 (String.length prefix) = prefix
         then Some (String.sub line (String.length prefix) (String.length line - String.length prefix))
         else None)

let pid_alive pid =
  try Unix.kill pid 0; true with Unix.Unix_error (Unix.ESRCH, _, _) -> false | _ -> true

let liveness ~dir =
  let status = status_path ~dir in
  if not (Sys.file_exists status) then `Unknown
  else
    let text = In_channel.with_open_text status In_channel.input_all in
    match (match find_status_field text "pid" with None -> None | Some s -> int_of_string_opt s) with
    | None -> `Unknown
    | Some pid -> if pid_alive pid then `Alive else `Dead pid

(* the first build has no event of its own: how long it has been running *)
let first_build ~dir =
  match liveness ~dir with
  | `Alive when latest_event_line ~dir = None ->
    let text = In_channel.with_open_text (status_path ~dir) In_channel.input_all in
    Option.bind (find_status_field text "started_at") float_of_string_opt
    |> Option.map (fun started -> Printf.sprintf "running for %ds" (int_of_float (Unix.gettimeofday () -. started))) (* the whole seconds that are over *)
  | _ -> None

let dead_message pid =
  Printf.sprintf "fennec dev is not running (recorded pid %d is dead). Restart with `fennec dev --agent`." pid

(* What kind of tool just ran. An EDIT tool names a file change: its verdict is awaited exactly (the
   sync cookie settles even an inert edit). A SHELL tool may or may not have written anything — most
   runs only read — so it gets the watcher's react window and no sync: a verdict if the watcher started
   a cycle (a sed, a heredoc, a checkout), else silence at once, never a cookie per `ls`. Anything else
   (a read, a search) is silent. A payload with no tool name is treated as an edit (the JSON harnesses
   scope us by matcher). Shell names are exact; edit names by verb (edit/write/patch/replace/apply/…). *)
let shell_tools = [ "bash"; "shell"; "exec_command"; "local_shell"; "run_shell_command"; "execute_command"; "run_terminal_cmd" ]

let tool_kind input =
  match (match payload_string input "tool_name" with Some t -> Some t | None -> payload_string input "toolName") with
  | None -> `Edit
  | Some t ->
    let n = String.lowercase_ascii t in
    let has s = find_sub n s <> None in
    if List.mem n shell_tools then `Shell
    else if has "edit" || has "write" || has "patch" || has "replac" || has "apply" || has "new_file" || has "create" || has "modify" then `Edit
    else `Other

let%test_unit "tool_kind: edits, shell runs, and everything else" =
  let chk = Hunt_unit.check in
  let kind name = tool_kind (Printf.sprintf {|{"tool_name":%S}|} name) in
  let kind2 name = tool_kind (Printf.sprintf {|{"toolName":%S}|} name) in
  List.iter (fun n -> chk (n ^ " is an edit") (kind n = `Edit)) [ "write_file"; "Write"; "apply_patch"; "Edit"; "MultiEdit"; "replace" ];
  chk "Cline write_to_file (toolName) is an edit" (kind2 "write_to_file" = `Edit);
  List.iter (fun n -> chk (n ^ " is a shell run") (kind n = `Shell))
    [ "Bash"; "shell"; "exec_command"; "run_shell_command"; "execute_command" ];
  List.iter (fun n -> chk (n ^ " is neither") (kind n = `Other)) [ "read_files"; "run_commands"; "Grep"; "Read" ];
  chk "no tool name in payload → treated as an edit (matcher already scoped us)" (tool_kind "{}" = `Edit)

(* SESSION-level key (not session+tool): a pre-tool mark and the post-tool hook for the SAME edit must
   land on the same key so the hook reads exactly this edit's pre-state. The two events carry the same
   session id but not necessarily the same tool-call id (and some harnesses omit it), so keying on the
   session is what correlates them. The pre-tool hook fires immediately before the edit, so the latest
   mark for a session is precisely that edit's lower bound. Falls back to a tool id, else nothing. *)
let marker_key input =
  let pick names = List.find_map (fun name -> payload_string input name) names in
  match pick [ "session_id"; "sessionId"; "conversation_id"; "conversationId" ] with
  | Some s -> Some (sanitize s)
  | None -> ( match pick [ "tool_use_id"; "toolUseId"; "toolUseID"; "call_id"; "callId" ] with Some t -> Some (sanitize t) | None -> None)

let%test_unit "payload fields are read structurally: any formatting, never from inside a string value" =
  let chk = Hunt_unit.check in
  (* pretty-printed (spaces after colons, newlines) — the shape a formatter-happy harness sends *)
  let spaced = "{\n  \"session_id\": \"real-session\",\n  \"tool_name\": \"Write\",\n  \"tool_input\": {\n    \"file_path\": \"/p/a.ml\",\n    \"content\": \"let x = {|{\\\"session_id\\\":\\\"evil\\\",\\\"file_path\\\":\\\"/evil\\\"}|}\"\n  }\n}" in
  chk "spaced session id" (payload_string spaced "session_id" = Some "real-session");
  chk "the nested file_path, not text inside the content" (payload_string spaced "file_path" = Some "/p/a.ml");
  chk "the marker key comes from the real session" (marker_key spaced = Some "real-session");
  chk "a top-level field wins over a nested namesake"
    (payload_string {|{"tool_input":{"cwd":"/nested"},"cwd":"/top"}|} "cwd" = Some "/top");
  chk "not JSON ⇒ no field (never a crash)" (payload_string "not json at all" "cwd" = None)

let marker_path ~dir key = Filename.concat (marker_dir ~dir) (key ^ ".mark")

(* the harness's SESSION id only (a tool-call id is not a session) — the key per-session ownership and
   feedback hang on; None = the anonymous session *)
let session_key input =
  List.find_map (fun name -> payload_string input name) [ "session_id"; "sessionId"; "conversation_id"; "conversationId" ]
  |> Option.map sanitize

(* the files an edit tool is about to write: the one the payload names, or every file a Codex
   apply_patch names in its headers. None named, the write still counts — [""]: its session wrote
   something in this window (attribution), but no file to show *)
let edited_files input =
  match List.find_map (fun name -> payload_string input name) [ "file_path"; "filePath"; "path"; "target_file"; "absolute_path" ] with
  | Some f -> [ f ]
  | None -> (
    let cwd = Option.value (payload_string input "cwd") ~default:(Sys.getcwd ()) in
    match codex_patch_files ~cwd input with [] -> [ "" ] | fs -> fs)

let%test_unit "a Codex apply_patch records every file its headers name, absolute against the payload cwd" =
  let patch = "*** Begin Patch\n*** Update File: web/a.ml\n@@\n-x\n+y\n*** Add File: /abs/b.ml\n+z\n*** Update File: web/a.ml\n*** End Patch" in
  let input = Yojson.Safe.to_string (`Assoc [
    "session_id", `String "s1"; "tool_name", `String "apply_patch"; "cwd", `String "/proj";
    "tool_input", `Assoc ["command", `String patch]]) in
  Hunt_unit.check "both files, once each" (edited_files input = [ "/abs/b.ml"; "/proj/web/a.ml" ]);
  Hunt_unit.check "a named file_path wins" (edited_files {|{"tool_name":"Edit","tool_input":{"file_path":"/p/x.ml"}}|} = [ "/p/x.ml" ]);
  Hunt_unit.check "none named: an anonymous write" (edited_files {|{"tool_name":"Edit"}|} = [ "" ])

let mark ~dir ~input =
  (* The pre-tool mark fires on EVERY edit in EVERY project (it's the always-on pre-hook). Where there
     is no dev journal — a non-fennec edit — do nothing and litter nothing. *)
  if not (Sys.file_exists (events_path ~dir)) then 0
  else begin
    mkdir_p (marker_dir ~dir);
    let id = Option.value (latest_id ~dir) ~default:0 in
    (match marker_key input with None -> () | Some key -> write_file (marker_path ~dir key) (string_of_int id ^ "\n"));
    (match tool_kind input, session_key input with
     | `Edit, Some session ->
       List.iter
         (fun file -> append_line (writes_path ~dir) (Printf.sprintf "{\"session\":%s,\"file\":%s}" (json_escape session) (json_escape file)))
         (edited_files input)
     | _ -> ());
    id
  end

let marked_after ~dir ~input =
  match marker_key input with
  | None -> None
  | Some key ->
    let path = marker_path ~dir key in
    if not (Sys.file_exists path) then None
    else In_channel.with_open_text path In_channel.input_all |> String.trim |> int_of_string_opt

let explicit_after input =
  List.find_map (fun name -> payload_int input name)
    [ "fennec_agent_after_id"; "fennecAgentAfterId"; "after_id"; "afterId" ]

let cursor_after ~dir =
  let path = cursor_path ~dir in
  if Sys.file_exists path then
    In_channel.with_open_text path In_channel.input_all |> String.trim |> int_of_string_opt |> Option.value ~default:0
  else 0

let set_cursor ~dir id = write_file (cursor_path ~dir) (string_of_int id ^ "\n")

let wait_next ?after ~dir ~timeout () =
  let events = events_path ~dir in
  let deadline = Unix.gettimeofday () +. timeout in
  let rec wait_for_journal () =
    if Sys.file_exists events then Ok ()
    else if Unix.gettimeofday () >= deadline then
      Error (Printf.sprintf "fennec agent: no event journal at %s; start `fennec dev --agent` first" events)
    else (Unix.sleepf 0.05; wait_for_journal ())
  in
  match wait_for_journal () with
  | Error _ as e -> e
  | Ok () ->
    let after = match after with Some id -> id | None -> Option.value (latest_id ~dir) ~default:0 in
    match first_event_after ~dir ~after with
    | Some found -> Ok found
    | None -> (
    match liveness ~dir with
    | `Dead pid -> Error (dead_message pid)
    | `Alive | `Unknown ->
    let start = (Unix.stat events).Unix.st_size in
    let rd, wr = Unix.pipe () in
    let pid = Unix.create_process "tail" [| "tail"; "-c"; Printf.sprintf "+%d" (start + 1); "-f"; events |] Unix.stdin wr Unix.stderr in
    Unix.close wr;
    Fun.protect
      ~finally:(fun () ->
        (try Unix.kill pid Sys.sigterm with _ -> ());
        (try ignore (Unix.waitpid [] pid) with _ -> ());
        (try Unix.close rd with _ -> ()))
      (fun () ->
        let buf = Bytes.create 4096 in
        let pending = Buffer.create 256 in
        let rec loop () =
          let now = Unix.gettimeofday () in
          if now >= deadline then
            let why = match first_build ~dir with Some running -> "; the first build is " ^ running | None -> "" in
            Error (Printf.sprintf "fennec agent: no dev event within %.0fs%s" timeout why)
          else
            let wait = min 0.25 (deadline -. now) in
            let readable, _, _ = Unix.select [ rd ] [] [] wait in
            if readable = [] then
              match liveness ~dir with
              | `Dead pid -> Error (dead_message pid)
              | `Alive | `Unknown -> loop ()
            else
              let n = Unix.read rd buf 0 (Bytes.length buf) in
              if n = 0 then Error "fennec agent: event stream ended"
              else (
                Buffer.add_subbytes pending buf 0 n;
                let s = Buffer.contents pending in
                match find_sub s "\n" with
                | Some i ->
                  let line = String.sub s 0 i in
                  let id = Option.value (event_id line) ~default:(after + 1) in
                  if id > after then Ok (id, summarize_event line) else loop ()
                | None -> loop ())
        in
        loop ()))

let%test_unit "wait_after ignores stale events already in the journal" =
  let chk = Hunt_unit.check in
  with_temp_agent (fun dir ->
      let t = start ~dir ~root:"/tmp/fennec-agent-test" () in
      emit t ~kind:"ready" ~summary:"ready" ();
      emit t ~kind:"reload" ~summary:"fresh reload" ();
      match wait_next ~after:1 ~dir ~timeout:0.1 () with
      | Ok (2, "fresh reload") -> ()
      | Ok (_id, s) -> chk ("unexpected event: " ^ s) false
      | Error msg -> chk ("unexpected error: " ^ msg) false)

let%test_unit "runtime errors do NOT enter the edit->verdict journal [budget 500ms: waits out its 50 ms timeout]" =
  let chk = Hunt_unit.check in
  with_temp_agent (fun dir ->
      let t = start ~dir ~root:"/tmp/fennec-agent-test" () in
      emit t ~kind:"ready" ~summary:"ready" ();
      emit_error t (err_access "/boom");
      chk "events latest id is unchanged by an error" (latest_id ~dir = Some 1);
      match wait_next ~after:1 ~dir ~timeout:0.05 () with
      | Error _ -> () (* good: the error never materialised as an edit event *)
      | Ok (_, s) -> chk ("an error leaked into events.jsonl: " ^ s) false)

(* How long the watcher gets to react to an edit on its own before the hook asks it to (the sync
   cookie, below). dune's watcher starts a cycle ~13 ms after a relevant change; this bounds only how
   soon an INERT edit (a doc, a file nothing builds from) is recognized — never correctness. *)
let react_window = 0.06

let status_root ~dir =
  match In_channel.with_open_text (status_path ~dir) In_channel.input_all with
  | text -> find_status_field text "root"
  | exception Sys_error _ -> None

(* One journal line past [after], classified for the wait: the watcher started a cycle; a CHURN settle
   (a cycle no edit stands behind: listing-only triggers, nothing served, no tests — see
   {!Fennec_dev.Verdict.is_churn}); or a real verdict. Startup lines are neither. *)
let classify ~after line =
  match event_id line with
  | Some id when id > after -> (
    match event_kind line with
    | Some "building" -> `Building id
    | Some "ready" -> `Skip
    | Some "churn" -> `Churn id
    | _ -> `Verdict (id, summarize_event line))
  | _ -> `Skip

(* The post-edit hook's wait: the verdict of THIS edit, or None for silence — exact, no grace guess.

   A relevant edit makes the watcher start a cycle within milliseconds; its settle is the answer. When
   nothing starts within [react_window], the hook drops a SYNC COOKIE — a uniquely named file in the
   workspace root, a directory the watcher watches, so it ALWAYS starts a cycle — and because the file-
   event stream is ordered, the watcher has then seen this edit too. The cookie's cycle settles either
   with real work (the edit was relevant after all: its verdict) or as churn: the edit is inert, None.
   The cookie goes the moment the watcher reacts (its removal is one more churn cycle, which no edit
   ever claims: churn is never a verdict). A churn settle seen before syncing (say, the edit created a
   file nothing builds from) triggers the sync too, so the answer is always the watcher's, not a guess.
   None also on [timeout] or a dead server; the cursor stays put, so a slow verdict is re-offered. *)
let wait_settle ?(sync_allowed = true) ~after ~dir ~timeout () =
  let events = events_path ~dir in
  let t0 = Unix.gettimeofday () in
  let cookie = ref None and synced = ref false and reacted_to_sync = ref false and saw_building = ref false in
  (* the journal's last id when the cookie was made: only LATER lines can be the watcher's reaction to
     it — older ones (even unread ones past [after]) were written before it existed *)
  let sync_mark = ref max_int in
  let drop_cookie () =
    match !cookie with
    | Some path -> (try Sys.remove path with _ -> ()); cookie := None
    | None -> ()
  in
  (* false ⇒ no root to sync in (no status): the caller falls back to answering None now *)
  let sync () =
    synced := true;
    if not sync_allowed then false
    else begin
      sync_mark := Option.value (latest_id ~dir) ~default:0;
      match status_root ~dir with
      | None -> false
      | Some root -> (
        let path = Filename.concat root (Printf.sprintf ".fennec-sync-%d" (Unix.getpid ())) in
        match close_out (open_out path) with () -> cookie := Some path; true | exception Sys_error _ -> false)
    end
  in
  (* advance on one line; [Some answer] ends the wait *)
  let step line =
    match classify ~after line with
    | `Building id ->
      saw_building := true;
      if !synced && id > !sync_mark then (reacted_to_sync := true; drop_cookie ());
      None
    | `Churn id ->
      if !synced && !reacted_to_sync && id > !sync_mark then Some None (* the cookie's own cycle: inert *)
      else if !synced then None
      else if sync () then None
      else Some None
    | `Verdict r -> Some (Some r)
    | `Skip -> None
  in
  Fun.protect ~finally:drop_cookie @@ fun () ->
  (* 1) what is already on disk past [after] (an in-flight build's marker primes [saw_building]).
     Snapshot the size BEFORE scanning, so a line appended in between stays inside the follow range. *)
  let start = (try (Unix.stat events).Unix.st_size with _ -> 0) in
  let scanned =
    if not (Sys.file_exists events) then None
    else
      In_channel.with_open_text events (fun ic ->
        let rec loop () =
          match input_line ic with
          | line -> ( match step line with Some answer -> Some answer | None -> loop ())
          | exception End_of_file -> None
        in
        loop ())
  in
  match scanned with
  | Some answer -> answer
  | None ->
    (* 2) follow newly appended lines until an answer, the timeout, or the server dying *)
    let rd, wr = Unix.pipe () in
    let pid = Unix.create_process "tail" [| "tail"; "-c"; Printf.sprintf "+%d" (start + 1); "-f"; events |] Unix.stdin wr Unix.stderr in
    Unix.close wr;
    Fun.protect
      ~finally:(fun () ->
        (try Unix.kill pid Sys.sigterm with _ -> ());
        (try ignore (Unix.waitpid [] pid) with _ -> ());
        (try Unix.close rd with _ -> ()))
      (fun () ->
        let buf = Bytes.create 4096 and pending = Buffer.create 256 in
        let answer = ref None in
        let drain () =
          let rec go () =
            let s = Buffer.contents pending in
            match find_sub s "\n" with
            | None -> ()
            | Some i ->
              let line = String.sub s 0 i in
              Buffer.clear pending;
              Buffer.add_string pending (String.sub s (i + 1) (String.length s - i - 1));
              (match step line with Some a -> answer := Some a | None -> go ())
          in
          go ()
        in
        while !answer = None do
          let elapsed = Unix.gettimeofday () -. t0 in
          if elapsed >= timeout then answer := Some None
          else if (not !saw_building) && (not !synced) && elapsed >= react_window then
            (if not (sync ()) then answer := Some None)
          else
            (* wake at the react window while it matters, else poll liveness every 0.2 s *)
            let next = if !saw_building || !synced then 0.2 else react_window -. elapsed in
            let wait = Float.max 0.001 (Float.min next (timeout -. elapsed)) in
            let readable, _, _ = (try Unix.select [ rd ] [] [] wait with _ -> ([], [], [])) in
            if readable = [] then (match liveness ~dir with `Dead _ -> answer := Some None | _ -> ())
            else
              let n = (try Unix.read rd buf 0 (Bytes.length buf) with _ -> 0) in
              if n = 0 then answer := Some None else (Buffer.add_subbytes pending buf 0 n; drain ())
        done;
        Option.join !answer)

(* The harness-AGNOSTIC feedback an editing agent should see after one tool ran: the next settled
   verdict (or an advisory timeout / "dev not running" line), followed by any NEW runtime HTTP errors
   since the last hook (the error stream never enters the edit→verdict journal). The lower bound is an
   explicit override in the payload, else the id we marked before the tool, else our read cursor; a
   delivered verdict advances the cursor so each is reported once. A harness adapter wraps this text in
   its own injection JSON ({!Harness.render_feedback}) — the ONLY per-harness step. *)
(* ──── the answer log ──── every hook answer (live server only) with its latency and outcome, so
   "the hooks feel slow" is a measurement, not an impression: `fennec agent status` prints medians. *)
let answers_path ~dir = Filename.concat dir "answers.jsonl"
let answers_cap = 512 * 1024 (* bytes; then rotated to answers.jsonl.1 — bounded forever *)
let answers_window = 500 (* the summary reads the most recent answers only *)

let record_answer ~dir ~harness ~tool ~kind ~outcome ~ms =
  try
    let path = answers_path ~dir in
    (match (Unix.stat path).Unix.st_size with n when n > answers_cap -> Unix.rename path (path ^ ".1") | _ -> () | exception _ -> ());
    append_line path
      (Printf.sprintf {|{"ts":%.3f,"harness":%s,"tool":%s,"kind":"%s","outcome":"%s","ms":%.1f}|} (Unix.gettimeofday ())
         (json_escape harness) (json_escape tool) kind outcome ms)
  with _ -> () (* measurement must never break the hook *)

let percentile p sorted =
  let n = Array.length sorted in
  sorted.(min (n - 1) (int_of_float (Float.round (p *. float_of_int (n - 1)))))

let%test "percentile picks the nearest rank" =
  let a = [| 1.; 2.; 3.; 4.; 5.; 6.; 7.; 8.; 9.; 10. |] in
  percentile 0.5 a = 6. && percentile 0.9 a = 9. && percentile 0.5 [| 7. |] = 7.

(* "answers=N" then one line per kind.outcome: count + p50/p90 latency *)
let answers_summary ~dir =
  let path = answers_path ~dir in
  if not (Sys.file_exists path) then ""
  else
    let lines = try In_channel.with_open_text path In_channel.input_lines with _ -> [] in
    let n_all = List.length lines in
    let lines = List.filteri (fun i _ -> i >= n_all - answers_window) lines in
    let rows =
      List.filter_map (fun line ->
          match Yojson.Safe.from_string line with
          | `Assoc fs -> (
            match (List.assoc_opt "kind" fs, List.assoc_opt "outcome" fs, List.assoc_opt "ms" fs) with
            | Some (`String k), Some (`String o), Some ((`Float _ | `Int _) as m) ->
              Some (k ^ "." ^ o, match m with `Float f -> f | `Int i -> float_of_int i | _ -> 0.)
            | _ -> None)
          | _ -> None
          | exception _ -> None)
        lines
    in
    if rows = [] then ""
    else
      let keys = List.sort_uniq compare (List.map fst rows) in
      Printf.sprintf "answers=%d\n" (List.length rows)
      ^ String.concat ""
          (List.map (fun k ->
               let ms = Array.of_list (List.filter_map (fun (k', m) -> if k' = k then Some m else None) rows) in
               Array.sort compare ms;
               Printf.sprintf "answer.%s=n=%d p50=%.0fms p90=%.0fms\n" k (Array.length ms) (percentile 0.5 ms) (percentile 0.9 ms))
             keys)

let feedback_text ?(harness = "unknown") ~dir ~timeout ~input () =
  (* The always-on hook fires on every edit and shell run in EVERY project; it must be SILENT unless a
     dev server is actually live for this one. A read/search tool (Cline fires us on every tool) → "".
     Then [`Unknown] (no journal here — a non-fennec edit) and [`Dead] (the server was stopped/killed —
     the functional "detach") both return "" so the harness injects nothing. Only [`Alive] waits:
     exactly for an edit, within the react window for a shell run ({!tool_kind}). *)
  match tool_kind input with
  | `Other -> ""
  | (`Edit | `Shell) as kind ->
  match liveness ~dir with
  | `Unknown | `Dead _ -> ""
  (* the first build has this edit in it, and may take minutes *)
  | `Alive when first_build ~dir <> None -> ""
  | `Alive ->
    let after =
      match explicit_after input with
      | Some id -> id
      | None -> ( match marked_after ~dir ~input with Some id -> id | None -> cursor_after ~dir)
    in
    let t0 = Unix.gettimeofday () in
    let settled = wait_settle ~sync_allowed:(kind = `Edit) ~after ~dir ~timeout () in
    let ms = (Unix.gettimeofday () -. t0) *. 1000. in
    let tool = Option.value ~default:"" (match payload_string input "tool_name" with Some t -> Some t | None -> payload_string input "toolName") in
    let outcome = match settled with Some _ -> "verdict" | None when ms >= timeout *. 1000. -> "timeout" | None -> "silent" in
    record_answer ~dir ~harness ~tool ~kind:(match kind with `Edit -> "edit" | `Shell -> "shell") ~outcome ~ms;
    let feedback =
      match settled with
      | Some (id, s) ->
        set_cursor ~dir id;
        let findings = Option.fold ~none:[] ~some:Finding.of_event_line (event_line ~dir id) in
        "Fennec dev feedback after this tool:\n" ^ Session.answer ~dir ~session:(session_key input) ~summary:s ~findings ^ "\n"
      (* None = an inert edit (the watcher confirmed nothing rebuilds), or a build slower than [timeout];
         the cursor stays put, so the next hook picks the verdict up. Stay quiet rather than nag. *)
      | None -> ""
    in
    feedback ^ errors_note_for_hook ~dir

let%test_unit "mark plus hook catches an event that settled before post hook starts" =
  let chk = Hunt_unit.check in
  with_temp_agent (fun dir ->
      let t = start ~dir ~root:"/tmp/fennec-agent-test" () in
      emit t ~kind:"ready" ~summary:"ready" ();
      let input = {|{"session_id":"s1","tool_use_id":"t1","hook_event_name":"PostToolUse"}|} in
      chk "mark snapshots id 1" (mark ~dir ~input = 1);
      emit t ~kind:"reload" ~summary:"post-edit reload" ();
      let text = feedback_text ~dir ~timeout:0.1 ~input () in
      chk "feedback includes the post-edit verdict" (contains_ text "post-edit reload"))

let%test_unit "plain post-tool hook catches already-settled feedback without mark" =
  let chk = Hunt_unit.check in
  with_temp_agent (fun dir ->
      let t = start ~dir ~root:"/tmp/fennec-agent-test" () in
      emit t ~kind:"ready" ~summary:"ready" ();
      emit t ~kind:"reload" ~summary:"settled before hook ran" ();
      let text = feedback_text ~dir ~timeout:0.1 ~input:"{}" () in
      chk "feedback skips ready and returns the settled verdict" (contains_ text "settled before hook ran");
      emit t ~kind:"idle" ~summary:"second feedback" ();
      let text = feedback_text ~dir ~timeout:0.1 ~input:"{}" () in
      chk "the read cursor advances" (contains_ text "second feedback");
      chk "a delivered verdict is not replayed" (not (contains_ text "settled before hook ran")))

(* the always-on hook must be INVISIBLE unless there is a live server with a verdict to give. *)
let%test_unit "feedback_text is silent when nothing settles within its timeout [budget 500ms: waits out its 50 ms timeout]" =
  let chk = Hunt_unit.check in
  with_temp_agent (fun dir ->
      let _t = start ~dir ~root:"/tmp/fennec-agent-test" () in (* status pid = us ⇒ Alive *)
      let text = feedback_text ~dir ~timeout:0.05 ~input:"{}" () in
      chk "no verdict ⇒ empty (no advisory, no crash)" (text = ""))

let%test_unit "feedback_text is silent when the dev server is dead (functional detach on kill)" =
  let chk = Hunt_unit.check in
  with_temp_agent (fun dir ->
      let t = start ~dir ~root:"/tmp/fennec-agent-test" () in
      emit t ~kind:"reload" ~summary:"a verdict from before the server died" ();
      write_file (status_path ~dir) "pid=999999\nroot=/tmp/x\n"; (* a pid that does not exist ⇒ Dead *)
      let text = feedback_text ~dir ~timeout:0.1 ~input:"{}" () in
      chk "dead server ⇒ no injection" (text = ""))

let%test_unit "feedback_text is silent with no journal at all (a non-fennec edit elsewhere)" =
  let chk = Hunt_unit.check in
  with_temp_agent (fun dir ->
      (* no [start] ⇒ no status file ⇒ liveness Unknown *)
      let text = feedback_text ~dir ~timeout:0.1 ~input:"{}" () in
      chk "no server here ⇒ no injection" (text = ""))

let%test_unit "a churn settle is never an edit's verdict: the real settle after it is" =
  let chk = Hunt_unit.check in
  with_temp_agent (fun dir ->
      let root = dir ^ "-root" in
      Unix.mkdir root 0o755;
      Fun.protect ~finally:(fun () -> Dirs.remove_tree root) @@ fun () ->
      let t = start ~dir ~root () in
      emit t ~kind:"building" ~summary:"building…" ();
      emit t ~kind:"churn" ~summary:"build ok · no served change" ~trigger:[ ". changed" ] ();
      emit t ~kind:"building" ~summary:"building…" ();
      emit t ~kind:"reload" ~summary:"index.mlx changed · reload" ();
      let text = feedback_text ~dir ~timeout:2.0 ~input:"{}" () in
      chk "the churn cycle is skipped" (not (contains_ text "no served change"));
      chk "the edit's own verdict is delivered" (contains_ text "index.mlx changed · reload"))

let%test_unit "feedback_text skips the building marker and returns the settle past it" =
  let chk = Hunt_unit.check in
  with_temp_agent (fun dir ->
      let t = start ~dir ~root:"/tmp/fennec-agent-test" () in
      emit t ~kind:"building" ~summary:"building…" ();
      emit t ~kind:"reload" ~summary:"index.mlx changed · backend restart" ();
      let text = feedback_text ~dir ~timeout:0.2 ~input:"{}" () in
      chk "building marker not injected" (not (contains_ text "building"));
      chk "the settle past it is" (contains_ text "index.mlx changed"))

(* a shell run gets the watcher's react window and never a sync: a read-only command (the norm) is
   silent at once — no cookie, no wait beyond the window *)
let%test_unit "a shell run that changed nothing is silent within the react window, with no cookie [budget 1000ms: waits out the react window]" =
  let chk = Hunt_unit.check in
  with_temp_agent (fun dir ->
      let root = dir ^ "-root" in
      Unix.mkdir root 0o755;
      Fun.protect ~finally:(fun () -> Dirs.remove_tree root) @@ fun () ->
      let _t = start ~dir ~root () in
      let t0 = Unix.gettimeofday () in
      let text = feedback_text ~dir ~timeout:5.0 ~input:{|{"tool_name":"Bash"}|} () in
      let took = Unix.gettimeofday () -. t0 in
      chk "silent" (text = "");
      chk (Printf.sprintf "within the react window, not the timeout (%.3fs)" took) (took < 0.5);
      chk "no sync cookie for a shell run" (not (Array.exists (fun f -> String.length f > 12 && String.sub f 0 12 = ".fennec-sync") (Sys.readdir root))))

let%test_unit "a shell run that wrote a watched file gets that cycle's verdict" =
  let chk = Hunt_unit.check in
  with_temp_agent (fun dir ->
      let t = start ~dir ~root:"/tmp/fennec-agent-test" () in
      emit t ~kind:"building" ~summary:"building…" ();
      emit t ~kind:"reload" ~summary:"index.mlx changed · reload" ();
      let text = feedback_text ~dir ~timeout:2.0 ~input:{|{"tool_name":"Bash"}|} () in
      chk "the shell-written edit's verdict" (contains_ text "index.mlx changed · reload"))

(* A fake watcher in a domain of its own: waits for the hook's sync cookie in [root], then answers like
   dune does — a cycle starts ("building"), the hook removes the cookie, the cycle settles as churn. *)
let%fixture fake_watcher_ t ~root =
  Domain.spawn (fun () ->
    let cookie_present () = Array.exists (fun f -> String.length f > 13 && String.sub f 0 13 = ".fennec-sync-") (Sys.readdir root) in
    let rec until p n = if n > 0 && not (p ()) then (Unix.sleepf 0.005; until p (n - 1)) in
    until cookie_present 1000;
    emit t ~kind:"building" ~summary:"building…" ();
    until (fun () -> not (cookie_present ())) 1000;
    emit t ~kind:"churn" ~summary:"build ok · no served change" ~trigger:[ ". changed" ] ())

let%test_unit "an inert edit is answered EXACTLY via the sync cookie: silent, fast, cookie gone [budget 1000ms: a watcher beside it answers]" =
  let chk = Hunt_unit.check in
  with_temp_agent (fun dir ->
      let root = dir ^ "-root" in
      Unix.mkdir root 0o755;
      Fun.protect ~finally:(fun () -> Dirs.remove_tree root) @@ fun () ->
      let t = start ~dir ~root () in
      emit t ~kind:"ready" ~summary:"ready" ();
      let watcher = fake_watcher_ t ~root in
      let t0 = Unix.gettimeofday () in
      let text = feedback_text ~dir ~timeout:5.0 ~input:"{}" () in
      let took = Unix.gettimeofday () -. t0 in
      Domain.join watcher;
      chk "inert ⇒ silent" (text = "");
      chk (Printf.sprintf "answered by the watcher, not a grace guess or the timeout (%.2fs)" took) (took < 1.0);
      chk "the cookie is gone" (not (Array.exists (fun f -> String.length f > 12 && String.sub f 0 12 = ".fennec-sync") (Sys.readdir root))))

let%test_unit "feedback_text carries the runtime-error note alongside the edit verdict" =
  let chk = Hunt_unit.check in
  with_temp_agent (fun dir ->
      let t = start ~dir ~root:"/tmp/fennec-agent-test" () in
      emit t ~kind:"ready" ~summary:"ready" ();
      emit t ~kind:"reload" ~summary:"rebuilt ok" ();
      emit_error t (err_access ~error:(Some "downstream 503") "/api");
      let text = feedback_text ~dir ~timeout:0.1 ~input:"{}" () in
      chk "the edit verdict is present" (contains_ text "rebuilt ok");
      chk "the runtime error is present" (contains_ text "downstream 503"))

(* The stop gate (a harness's turn-end hook): with a live dev server, block the session's stop ONCE per
   verdict while that verdict holds problems its own edits introduced. Silent everywhere else. *)
let stop_reason ~dir ~input =
  (* a turn the user aborted (or that errored) ends there: never auto-continue it (Cursor's [status]) *)
  let ended_by_user = match payload_string input "status" with Some ("aborted" | "error") -> true | _ -> false in
  match session_key input, liveness ~dir with
  | _ when ended_by_user -> None
  | Some session, `Alive -> (
    match latest_verdict_line ~dir with
    | None -> None
    | Some line -> (
      match event_id line with
      | None -> None
      | Some event_id -> Session.gate ~dir ~session ~event_id ~findings:(Finding.of_event_line line)))
  | _ -> None

let status ~dir =
  let status = status_path ~dir in
  let events = events_path ~dir in
  let base =
    if Sys.file_exists status then In_channel.with_open_text status In_channel.input_all
    else "not attached\nevents=" ^ events ^ "\n"
  in
  let alive =
    match liveness ~dir with
    | `Alive -> "alive=true\n"
    | `Dead pid -> Printf.sprintf "alive=false\nrestart=fennec dev --agent\nstale_pid=%d\n" pid
    | `Unknown -> "alive=unknown\n"
  in
  let latest =
    latest_event_line ~dir
    |> Option.map (fun line ->
           let id = Option.value (event_id line) ~default:0 in
           Printf.sprintf "latest_id=%d\nlatest=%s\n" id (summarize_event line))
  in
  let first_build = match first_build ~dir with Some running -> Printf.sprintf "first_build=%s\n" running | None -> "" in
  base ^ alive ^ first_build ^ Option.value latest ~default:"" ^ answers_summary ~dir

let%test_unit "during the first build an edit is not waited for, and who asks hears of it [budget 1000ms: files on disk]" =
  let chk = Hunt_unit.check in
  with_temp_agent (fun dir ->
      let t = start ~dir ~root:dir () in
      let t0 = Unix.gettimeofday () in
      chk "no word to the edit, at once" (feedback_text ~dir ~timeout:5. ~input:"{}" () = "" && Unix.gettimeofday () -. t0 < 1.);
      chk "the status says so" (contains_ (status ~dir) "first_build=running for 0s");
      (match wait_next ~dir ~timeout:0.01 () with
       | Error why -> chk "and so does who waits in vain" (contains_ why "the first build is running for 0s")
       | Ok _ -> chk "nothing to wait for" false);
      emit t ~kind:"ready" ~summary:"ready" ();
      chk "until there is something to report" (not (contains_ (status ~dir) "first_build")))

let%test_unit "status reports latest id and liveness" =
  let chk = Hunt_unit.check in
  with_temp_agent (fun dir ->
      let t = start ~dir ~port:9123 ~root:"/tmp/fennec-agent-test" () in
      emit t ~kind:"idle" ~summary:"build ok · no served change" ();
      let s = status ~dir in
      chk "status has latest id" (contains_ s "latest_id=1");
      chk "status has latest summary" (contains_ s "build ok");
      chk "status has alive" (contains_ s "alive=true");
      chk "status has port" (contains_ s "port=9123"))

let%test_unit "every live answer is logged; status summarizes count + p50/p90 per kind.outcome [budget 1500ms: waits out three hook timeouts]" =
  with_temp_agent (fun dir ->
      let t = start ~dir ~root:"/tmp/fennec-answers-test" () in
      emit t ~kind:"ready" ~summary:"ready" ();
      emit t ~kind:"reload" ~summary:"post-edit reload" ();
      ignore (feedback_text ~harness:"claude" ~dir ~timeout:0.1 ~input:{|{"tool_name":"Edit"}|} ());
      ignore (feedback_text ~harness:"codex" ~dir ~timeout:0.5 ~input:{|{"tool_name":"Bash"}|} ());
      ignore (feedback_text ~dir ~timeout:0.05 ~input:{|{"tool_name":"Read"}|} ()) (* not an answer: never logged *);
      let log = In_channel.with_open_text (answers_path ~dir) In_channel.input_all in
      let s = status ~dir in
      let chk = Hunt_unit.check in
      chk "two answers logged" (List.length (String.split_on_char '\n' (String.trim log)) = 2);
      chk "the edit got its verdict" (contains_ log {|"harness":"claude","tool":"Edit","kind":"edit","outcome":"verdict"|});
      chk "the shell run was silent" (contains_ log {|"harness":"codex","tool":"Bash","kind":"shell","outcome":"silent"|});
      chk "status counts them" (contains_ s "answers=2\n");
      chk "status prints a percentile line per kind.outcome" (contains_ s "answer.edit.verdict=n=1 p50=" && contains_ s "answer.shell.silent=n=1 p50="))
