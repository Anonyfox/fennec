type t = { dir : string; events : string; errors : string; mutable next_id : int; mutable next_error_id : int }

let dir t = t.dir
let events_path ~dir = Filename.concat dir "events.jsonl"
let status_path ~dir = Filename.concat dir "status"
(* The RUNTIME-ERROR stream lives in a SEPARATE file from [events.jsonl] on purpose: [events.jsonl] is
   the edit→verdict contract (mark/wait read it), and a flood of async HTTP errors must never
   perturb that id sequence. Errors get their own id space. *)
let errors_path ~dir = Filename.concat dir "errors.jsonl"
let mkdir_p dir =
  let rec go d =
    if d = "" || d = "." || d = "/" || Sys.file_exists d then ()
    else (go (Filename.dirname d); try Unix.mkdir d 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ())
  in
  go dir

let dir_of ~root = Filename.concat root ".fennec/agent"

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

let find_sub hay needle =
  let lh = String.length hay and ln = String.length needle in
  let rec go i = if ln = 0 then Some 0 else if i + ln > lh then None else if String.sub hay i ln = needle then Some i else go (i + 1) in
  go 0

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

let event_id line = find_int_field line "id"

(* Whoever waits for what comes after a number does so also when the dev server begins again in between. *)
let last_id events =
  let text = try In_channel.with_open_bin events In_channel.input_all with Sys_error _ -> "" in
  List.fold_left (fun last line -> max last (Option.value (event_id line) ~default:0)) 0 (String.split_on_char '\n' text)

let start ?dir ?port ?door ~root () =
  let dir = Option.value dir ~default:(dir_of ~root) in
  mkdir_p dir;
  let events = events_path ~dir in
  let errors = errors_path ~dir in
  let status = status_path ~dir in
  let last = last_id events in
  write_file events "";
  write_file errors "";
  write_file status
    (Printf.sprintf "pid=%d\nroot=%s\nevents=%s\nerrors=%s\nstarted_at=%.3f\n%s%s" (Unix.getpid ()) root events errors
       (Unix.gettimeofday ()) (match port with None -> "" | Some p -> Printf.sprintf "port=%d\n" p) (match door with None -> "" | Some path -> "door=" ^ path ^ "\n"));
  { dir; events; errors; next_id = last + 1; next_error_id = 1 }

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

let%test "the ids go on in the next session" =
  Hunt_unit.with_files [] (fun root ->
      let session () = let t = start ~root () in emit t ~kind:"saved" (); emit t ~kind:"served" (); last_id t.events in
      let first = session () in
      (first, session ()) = (2, 4))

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

let summarize_event line =
  match find_string_field line "summary" with
  | Some s -> unescape_json_string s
  | None -> (
    match find_string_field line "kind" with
    | Some k -> unescape_json_string k
    | None -> line)

let%test "summary parser reads escaped summary" =
  summarize_event "{\"kind\":\"reload\",\"summary\":\"file \\\"x\\\" reloaded\"}" = "file \"x\" reloaded"

let event_kind line = find_string_field line "kind" |> Option.map unescape_json_string

(* ── runtime error stream: read + format (the inverse of {!emit_error}) ──────────────────────────
   `fennec agent errors` is a process of its own, so this takes [~dir] and not the writer's [t]. *)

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

(* What a session has not heard of yet, and the number of the last one. The dev server asks with each answer, and looks into the file only when there is something. *)
let errors_after t after =
  let last = t.next_error_id - 1 in
  if last <= after then ("", last)
  else begin
    let lines = read_error_lines_after ~dir:t.dir ~after in
    let n = List.length lines and shown = 5 in
    let rows = List.map (fun line -> "  " ^ format_error_line line) (List.filteri (fun i _ -> i >= n - shown) lines) in
    let more = if n > shown then Printf.sprintf "\n  (+%d more — `fennec agent errors`)" (n - shown) else "" in
    (Printf.sprintf "\n%d runtime HTTP error(s) since your last check:\n%s%s\n" n (String.concat "\n" rows) more, last)
  end

let%test "failed requests are told from where one was, and no more than fit" =
  with_temp_agent (fun dir ->
      let t = start ~dir ~root:"/tmp/fennec-agent-test" () in
      let none = errors_after t 0 in
      List.iter (fun i -> emit_error t (err_access ~error:(Some (Printf.sprintf "nr %d" i)) "/a")) [ 1; 2; 3; 4; 5; 6; 7 ];
      let all, last = errors_after t 0 in
      let rest, _ = errors_after t 6 in
      none = ("", 0) && last = 7 && contains_ all "7 runtime" && contains_ all "(+2 more" && contains_ all "nr 7" && (not (contains_ all "nr 2")) && contains_ rest "nr 7" && (not (contains_ rest "nr 6")) && errors_after t 7 = ("", 7))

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
  Printf.sprintf "fennec dev is not running (recorded pid %d is dead). Start it with `fennec dev`." pid

(* that a build has begun is no answer *)
let is_told line = event_kind line <> Some "building"

let status_field ~dir name = match In_channel.with_open_text (status_path ~dir) In_channel.input_all with text -> find_status_field text name | exception Sys_error _ -> None
let door ~dir = status_field ~dir "door"
let port ~dir = if liveness ~dir = `Alive then Option.bind (status_field ~dir "port") int_of_string_opt else None

let%test "the port is that of a dev server that runs" =
  with_temp_agent (fun dir ->
      let nobody = port ~dir in
      ignore (start ~dir ~port:4500 ~root:"/tmp/fennec-agent-test" () : t);
      let running = port ~dir in
      write_file (status_path ~dir) "pid=99999999\nport=4500\n";
      (nobody, running, port ~dir) = (None, Some 4500, None))

(* the last word on what was saved since [after] *)
let verdict_after ~dir after =
  let newer line = is_told line && Option.fold ~none:false ~some:(fun id -> id > after) (event_id line) in
  match In_channel.with_open_text (events_path ~dir) In_channel.input_lines with
  | lines -> Option.map summarize_event (List.find_opt newer (List.rev lines))
  | exception Sys_error _ -> None

let%test "the last word since a mark, and none while it is being decided" =
  with_temp_agent (fun dir ->
      let t = start ~dir ~door:"/tmp/its door" ~root:"/tmp/fennec-agent-test" () in
      List.iter (fun (kind, summary) -> emit t ~kind ~summary ()) [ ("ready", "ready"); ("reload", "one"); ("reload", "two"); ("building", "…") ];
      verdict_after ~dir 1 = Some "two" && verdict_after ~dir 3 = None && door ~dir = Some "/tmp/its door")

let wait_next ?after ~dir ~timeout () =
  let events = events_path ~dir in
  let deadline = Unix.gettimeofday () +. timeout in
  let rec wait_for_journal () =
    if Sys.file_exists events then Ok ()
    else if Unix.gettimeofday () >= deadline then
      Error (Printf.sprintf "fennec agent: no event journal at %s; start `fennec dev` first" events)
    else (Unix.sleepf 0.05; wait_for_journal ())
  in
  match wait_for_journal () with
  | Error _ as e -> e
  | Ok () ->
    let after = match after with Some id -> id | None -> Option.value (latest_id ~dir) ~default:0 in
    let next line = match event_id line with Some id when id > after && is_told line -> Some (id, summarize_event line) | _ -> None in
    Follow.with_file events (fun journal ->
      let rec loop lines =
        match List.find_map next lines with
        | Some found -> Ok found
        | None -> (
          match liveness ~dir with
          | `Dead pid -> Error (dead_message pid)
          | `Alive | `Unknown ->
            let left = deadline -. Unix.gettimeofday () in
            if left > 0. then loop (Follow.wait journal (Float.min 0.25 left))
            else
              let why = match first_build ~dir with Some running -> "; the first build is " ^ running | None -> "" in
              Error (Printf.sprintf "fennec agent: no dev event within %.0fs%s" timeout why))
      in
      loop (Follow.lines journal))

let%test_unit "wait_after ignores stale events already in the journal" =
  let chk = Hunt_unit.check in
  with_temp_agent (fun dir ->
      let t = start ~dir ~root:"/tmp/fennec-agent-test" () in
      emit t ~kind:"ready" ~summary:"ready" ();
      emit t ~kind:"building" ~summary:"building…" ();
      emit t ~kind:"reload" ~summary:"fresh reload" ();
      match wait_next ~after:1 ~dir ~timeout:0.1 () with
      | Ok (3, "fresh reload") -> ()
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
    | `Dead pid -> Printf.sprintf "alive=false\nrestart=fennec dev\nstale_pid=%d\n" pid
    | `Unknown -> "alive=unknown\n"
  in
  let latest =
    latest_event_line ~dir
    |> Option.map (fun line ->
           let id = Option.value (event_id line) ~default:0 in
           Printf.sprintf "latest_id=%d\nlatest=%s\n" id (summarize_event line))
  in
  let first_build = match first_build ~dir with Some running -> Printf.sprintf "first_build=%s\n" running | None -> "" in
  base ^ alive ^ first_build ^ Option.value latest ~default:"" 

let%test_unit "who asks during the first build hears of it [budget 1000ms: files on disk]" =
  let chk = Hunt_unit.check in
  with_temp_agent (fun dir ->
      let t = start ~dir ~root:dir () in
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
