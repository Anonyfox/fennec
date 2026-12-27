(* The HARNESS ADAPTER and the shared "kit" every adapter is built from. One coding harness (Claude
   Code, Codex, Mistral Vibe) = one {!t} value registered in {!Registry}; adding a harness is a new
   value, never a change to the core or to this kit. An adapter owns only the LOAD-BEARING DELTAS:
   where its hook config lives, the matcher/event for an edit, and the exact JSON shape it wants the
   feedback wrapped in (the only thing the core can't be generic about). Everything mechanical —
   resolving the running fennec exe, the root guard, idempotent install/merge, removal — lives here. *)

type result = { harness : string; path : string; changed : bool; message : string }

(* A harness adapter. [install]/[uninstall] write or remove ONLY our marked hook, preserving the
   user's other settings. [render_feedback] wraps the harness-agnostic feedback text ({!Hook.after}) in this harness's injection JSON — the single per-harness output difference. *)
type t = {
  id : string;                                              (* stable key: "claude" | "codex" | "vibe" | … *)
  detect : unit -> bool;                                    (* env sniff so `agent attach` self-registers *)
  installed : unit -> bool;                                 (* harness present on this machine? gates auto-install so attaching never litters configs for harnesses you don't use *)
  install : unit -> result;                                 (* one universal, project-agnostic entry *)
  uninstall : unit -> result;
  render_feedback : event:string -> text:string -> string;
  render_stop : (string -> string) option;                  (* the turn-end hook's "keep going: <reason>" output; None = no stop gate for this harness *)
}

(* ── tiny IO + string helpers (Stdlib + Unix only; no dep back on the supervisor) ───────────────── *)

let getenv name = match Sys.getenv_opt name with Some "" | None -> None | Some v -> Some v
let home = Dirs.home

let mkdir_p dir =
  let rec go d =
    if d = "" || d = "." || d = "/" || Sys.file_exists d then ()
    else (go (Filename.dirname d); try Unix.mkdir d 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ())
  in
  go dir

let read_file path =
  if Sys.file_exists path then Some (In_channel.with_open_text path In_channel.input_all) else None

let write_file path s =
  mkdir_p (Filename.dirname path);
  let tmp = path ^ ".tmp" in
  Fun.protect
    ~finally:(fun () -> if Sys.file_exists tmp then try Sys.remove tmp with _ -> ())
    (fun () ->
      Out_channel.with_open_text tmp (fun oc -> output_string oc s);
      Sys.rename tmp path)

let json_escape = Journal.json_escape (* reuse the core's escaper — one JSON writer for the whole lib *)
let toml_basic_escape = json_escape

let contains hay needle =
  let lh = String.length hay and ln = String.length needle in
  let rec go i = i + ln <= lh && (String.sub hay i ln = needle || go (i + 1)) in
  ln = 0 || go 0

let find_sub hay needle =
  let lh = String.length hay and ln = String.length needle in
  let rec go i =
    if ln = 0 then Some 0 else if i + ln > lh then None else if String.sub hay i ln = needle then Some i else go (i + 1)
  in
  go 0

(* A whole path in argv.(0) is how it was called: by the small program that opam installs, which stays when the one that it has fetched
   makes room for the next version (prebuilt/main.ml) *)
let called_as ~argv0 ~exe ~cwd = if not (Filename.is_relative argv0) then argv0 else if Filename.is_relative exe then Filename.concat cwd exe else exe

let%test "a hook names what stays" =
  let exe = "/home/u/.cache/fennec/0.1.0-abc/fennec" in
  called_as ~argv0:"/home/u/.opam/5.4.1/bin/fennec" ~exe ~cwd:"/" = "/home/u/.opam/5.4.1/bin/fennec"
  && called_as ~argv0:"fennec" ~exe:"/usr/bin/fennec" ~cwd:"/" = "/usr/bin/fennec"
  && called_as ~argv0:"./fennec" ~exe:"./fennec" ~cwd:"/r" = "/r/./fennec"

let absolute_exe () = called_as ~argv0:Sys.argv.(0) ~exe:Sys.executable_name ~cwd:(Sys.getcwd ())

(* A dune build artifact: its path vanishes with the next [dune clean] (or a branch switch). *)
let is_build_artifact path = find_sub path "/_build/" <> None

let%test "is_build_artifact: only a path inside a dune _build tree" =
  is_build_artifact "/r/_build/default/cli/fennec.exe" && not (is_build_artifact "/home/u/.opam/5.4.1/bin/fennec")

(* where a build-artifact fennec is kept for the GLOBAL hooks: fennec's own state dir *)
let stable_hook_path () =
  Filename.concat (Filename.concat (Filename.concat (Dirs.state ()) "fennec") "bin") "fennec"

let rec mkdir_p dir =
  if dir <> "" && dir <> "/" && not (Sys.file_exists dir) then (mkdir_p (Filename.dirname dir); try Unix.mkdir dir 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ())

(* The binary the GLOBAL hooks run. It must outlive this process: a global hook that names a missing
   command breaks EVERY edit in EVERY repo. An installed fennec is stable as it is. A build artifact is
   COPIED to fennec's state dir (atomically: a running hook never sees half a binary) and the hooks name
   the copy — same version as the dev server that attached (no hook/journal skew, which a PATH fennec
   from another install would bring), surviving `dune clean`. If the copy can't be made, the artifact
   path is used as before. *)
let resolve_hook_exe ~exe ~dest =
  if not (is_build_artifact exe) then exe
  else
    let tmp = dest ^ ".tmp-" ^ string_of_int (Unix.getpid ()) in
    try
      mkdir_p (Filename.dirname dest);
      In_channel.with_open_bin exe (fun ic ->
          Out_channel.with_open_gen [ Open_wronly; Open_creat; Open_trunc; Open_binary ] 0o755 tmp (fun oc ->
              let buf = Bytes.create 65536 in
              let rec copy () = match In_channel.input ic buf 0 65536 with 0 -> () | n -> Out_channel.output oc buf 0 n; copy () in
              copy ()));
      Unix.rename tmp dest;
      dest
    with _ -> (try Sys.remove tmp with _ -> ()); exe

(* ──── the hook binary ──── *)
let%fixture with_tmp_dir_ f =
  let d = Filename.concat (Filename.get_temp_dir_name ()) (Printf.sprintf "fennec-hookexe-%d-%d" (Unix.getpid ()) (Random.bits ())) in
  Unix.mkdir d 0o755;
  Fun.protect ~finally:(fun () -> Dirs.remove_tree d) (fun () -> f d)

let%test "an installed fennec is used as it is (no copy)" =
  with_tmp_dir_ (fun d ->
      let dest = Filename.concat d "state/fennec" in
      resolve_hook_exe ~exe:"/usr/local/bin/fennec" ~dest = "/usr/local/bin/fennec" && not (Sys.file_exists dest))

let%test "a build artifact is copied to the stable path, executable and byte-identical [budget 250ms: copies a program on disk]" =
  with_tmp_dir_ (fun d ->
      let art_dir = Filename.concat d "_build/default/cli" in
      ignore (Sys.command ("mkdir -p " ^ Filename.quote art_dir));
      let exe = Filename.concat art_dir "fennec.exe" in
      Out_channel.with_open_bin exe (fun oc -> output_string oc "#!/bin/sh\necho fennec\n");
      Unix.chmod exe 0o755;
      let dest = Filename.concat d "state/fennec/bin/fennec" in
      let got = resolve_hook_exe ~exe ~dest in
      got = dest
      && In_channel.with_open_bin dest In_channel.input_all = "#!/bin/sh\necho fennec\n"
      && (Unix.stat dest).Unix.st_perm land 0o111 <> 0
      (* the copy survives the artifact going away (dune clean) *)
      && (Sys.remove exe; Sys.file_exists dest))

(* resolved once per process: the copy happens at most once per attach *)
let hook_exe = lazy (resolve_hook_exe ~exe:(absolute_exe ()) ~dest:(stable_hook_path ()))

(* ONE stable marker, baked as a trailing comment into our hook command. Constant (not per-project)
   because the installed hook is now UNIVERSAL — a single entry per harness serves every fennec repo —
   so the marker just identifies "our entry" for idempotent install, merge-safe replace, precise
   uninstall. *)
let marker = "fennec-fastlane"

(* The hook command every harness installs: re-exec the SAME fennec binary that installed it as
   `agent hook --harness <id>`. No baked root or journal dir, and no python guard — `agent hook`
   finds the project from the edited file at runtime and stays SILENT unless a dev server
   is live there (see {!Hook.after}). So one global entry serves every repo, costs ~0 when
   idle, and needs no `python3` on PATH. The trailing `# fennec-fastlane` is the marker; `--harness`
   selects the injection shape. *)
let agent_command ~harness_id =
  Filename.quote (Lazy.force hook_exe) ^ " agent hook --harness " ^ harness_id ^ " # " ^ marker

let%test "agent command carries the marker + the baked harness id, and execs fennec agent hook" =
  let c = agent_command ~harness_id:"vibe" in
  contains c "fennec-fastlane" && contains c "--harness vibe" && contains c "agent hook"

(* The PRE-tool command: the dev server hears that a tool begins, so that what it saves is this session's ({!Hook.before}). *)
let mark_command () =
  Filename.quote (Lazy.force hook_exe) ^ " agent mark --quiet # " ^ marker

(* The turn-END command (a harness's Stop hook): blocks the session's stop once per verdict while its
   own edits left problems ({!Hook.leaving}); silent otherwise. *)
let stop_command ~harness_id =
  Filename.quote (Lazy.force hook_exe) ^ " agent stop --harness " ^ harness_id ^ " # " ^ marker

(* ── the JSON-hooks kit: Claude Code + Codex both use a `hooks.PostToolUse[]` JSON file ─────────────
   (Codex's `hooks.json` mirrors Claude's `settings.json` shape; only the path, matcher and a trust
   step differ — those live in the adapters.) *)

(* [timeout] units differ by harness: Claude/Codex read seconds (default 15); Gemini reads
   MILLISECONDS, so its adapter passes 15000. The extra [statusMessage] is Claude's; other JSON
   harnesses ignore unknown fields. *)
(* [matcher] is omitted for an event that takes none (Claude's Stop) *)
let hook_entry_json ?(timeout = 15) ?matcher ~command () =
  `Assoc
    ((match matcher with Some m -> [ ("matcher", `String m) ] | None -> [])
    @ [ ( "hooks",
        `List
          [ `Assoc
              [ ("type", `String "command");
                ("command", `String command);
                ("timeout", `Int timeout);
                ("statusMessage", `String "Fennec feedback...") ] ] ) ])

let hook_json ?timeout ~event ?matcher ~command () =
  Yojson.Basic.pretty_to_string
    (`Assoc [ ("hooks", `Assoc [ (event, `List [ hook_entry_json ?timeout ?matcher ~command () ]) ]) ])
  ^ "\n"

let%test "hook json includes the post-tool matcher and command" =
  let json = hook_json ~event:"PostToolUse" ~matcher:"Edit|Write" ~command:"fennec agent hook" () in
  contains json "\"PostToolUse\"" && contains json "fennec agent hook"

let%test "gemini-style ms timeout threads into the entry" =
  let json = hook_json ~timeout:15000 ~event:"AfterTool" ~matcher:"write_file" ~command:"x" () in
  contains json "\"AfterTool\"" && contains json "15000"

let assoc_replace key value fields =
  let rec go acc = function
    | [] -> List.rev ((key, value) :: acc)
    | (k, _) :: rest when k = key -> List.rev_append acc ((key, value) :: rest)
    | field :: rest -> go (field :: acc) rest
  in
  go [] fields

(* parse an existing JSON config, drop our previously-marked PostToolUse entry, append the fresh one,
   and re-serialise — leaving every other key and hook untouched. *)
let merge_hook_json ?timeout ?matcher text ~event ~command ~marker =
  let open Yojson.Basic in
  match from_string text with
  | `Assoc fields ->
    let hooks_fields =
      match List.assoc_opt "hooks" fields with
      | None -> []
      | Some (`Assoc xs) -> xs
      | Some _ -> raise (Failure "existing hooks field is not a JSON object")
    in
    let current =
      match List.assoc_opt event hooks_fields with
      | None -> []
      | Some (`List xs) -> xs
      | Some _ -> raise (Failure ("existing " ^ event ^ " hooks field is not a JSON array"))
    in
    let keep entry = not (contains (to_string entry) marker) in
    let post = `List (List.filter keep current @ [ hook_entry_json ?timeout ?matcher ~command () ]) in
    let hooks = `Assoc (assoc_replace event post hooks_fields) in
    Ok (pretty_to_string (`Assoc (assoc_replace "hooks" hooks fields)) ^ "\n")
  | _ -> Error "existing config is not a JSON object; left unchanged"
  | exception Yojson.Json_error msg -> Error ("existing config is not valid JSON: " ^ msg)
  | exception Failure msg -> Error (msg ^ "; left unchanged")

let%test "merge preserves existing top-level settings" =
  match merge_hook_json "{\n  \"model\": \"haiku\"\n}\n" ~event:"PostToolUse" ~matcher:"Edit" ~command:"fennec agent hook" ~marker:"fennec-fastlane:abc" with
  | Ok json -> contains json "\"model\": \"haiku\"" && contains json "\"hooks\""
  | Error _ -> false

let%test "merge of a PreToolUse entry preserves an existing PostToolUse one" =
  (* installing the mark (pre) must not clobber the hook (post) — adapters install both into one file *)
  let with_post = "{\n  \"hooks\": {\"PostToolUse\": [{\"matcher\":\"Edit\",\"hooks\":[{\"type\":\"command\",\"command\":\"post # fennec-fastlane\"}]}]}\n}\n" in
  match merge_hook_json with_post ~event:"PreToolUse" ~matcher:"Edit" ~command:"mark # fennec-fastlane" ~marker:"fennec-fastlane" with
  | Ok json -> contains json "\"PreToolUse\"" && contains json "\"PostToolUse\"" && contains json "post # fennec-fastlane" && contains json "mark # fennec-fastlane"
  | Error _ -> false

let%test "merge refuses non-object settings" =
  match merge_hook_json "[]" ~event:"PostToolUse" ~matcher:"Edit" ~command:"fennec agent hook" ~marker:"fennec-fastlane:abc" with
  | Ok _ -> false
  | Error msg -> contains msg "not a JSON object"

let%test "merge replaces the marked fennec hook and keeps unrelated hooks" =
  let old =
    "{\n\
    \  \"hooks\": {\n\
    \    \"PostToolUse\": [\n\
    \      {\"matcher\":\"Bash\",\"hooks\":[{\"type\":\"command\",\"command\":\"echo old # fennec-fastlane:abc\"}]},\n\
    \      {\"matcher\":\"Bash\",\"hooks\":[{\"type\":\"command\",\"command\":\"echo keep\"}]}\n\
    \    ],\n\
    \    \"Stop\": [{\"hooks\":[{\"type\":\"command\",\"command\":\"echo stop\"}]}]\n\
    \  }\n\
     }"
  in
  match merge_hook_json old ~event:"PostToolUse" ~matcher:"Edit" ~command:"fennec agent hook # fennec-fastlane:abc" ~marker:"fennec-fastlane:abc" with
  | Error _ -> false
  | Ok json ->
    contains json "echo keep" && contains json "echo stop" && contains json "fennec agent hook" && not (contains json "echo old")

(* remove ONLY our marked PostToolUse entry from an existing JSON config (the detach side of merge);
   leaves the file otherwise byte-for-byte and reports whether anything changed. *)
let strip_hook_json text ~marker =
  let open Yojson.Basic in
  match from_string text with
  | `Assoc fields -> (
    match List.assoc_opt "hooks" fields with
    | Some (`Assoc hooks_fields) ->
      let changed = ref false in
      (* drop our marked entry from EVERY event array (PreToolUse + PostToolUse alike); drop an event
         key whose array we empty, then the hooks key if it empties — a fully pristine detach. *)
      let hooks_fields =
        List.filter_map
          (fun (event, v) ->
            match v with
            | `List current ->
              let kept = List.filter (fun e -> not (contains (to_string e) marker)) current in
              if List.length kept <> List.length current then changed := true;
              if kept = [] then None else Some (event, `List kept)
            | _ -> Some (event, v))
          hooks_fields
      in
      if not !changed then Ok (text, false)
      else
        let fields = if hooks_fields = [] then List.remove_assoc "hooks" fields else assoc_replace "hooks" (`Assoc hooks_fields) fields in
        Ok (pretty_to_string (`Assoc fields) ^ "\n", true)
    | _ -> Ok (text, false))
  | _ -> Ok (text, false)
  | exception Yojson.Json_error msg -> Error ("existing config is not valid JSON: " ^ msg)

let%test "strip removes our hook and reports the change, leaving others" =
  let old =
    "{\n\
    \  \"hooks\": {\n\
    \    \"PostToolUse\": [\n\
    \      {\"matcher\":\"Edit\",\"hooks\":[{\"type\":\"command\",\"command\":\"echo ours # fennec-fastlane:abc\"}]},\n\
    \      {\"matcher\":\"Bash\",\"hooks\":[{\"type\":\"command\",\"command\":\"echo keep\"}]}\n\
    \    ]\n\
    \  }\n\
     }"
  in
  match strip_hook_json old ~marker:"fennec-fastlane:abc" with
  | Ok (json, true) -> contains json "echo keep" && not (contains json "echo ours")
  | _ -> false

let%test "strip on a config without our hook is a no-op" =
  match strip_hook_json "{\n  \"model\": \"x\"\n}\n" ~marker:"fennec-fastlane:abc" with
  | Ok (_, false) -> true
  | _ -> false

let%test "strip the ONLY hook leaves no empty hooks/PostToolUse residue" =
  let only = "{\n  \"model\": \"x\",\n  \"hooks\": {\"PostToolUse\": [{\"matcher\":\"Edit\",\"hooks\":[{\"type\":\"command\",\"command\":\"c # fennec-fastlane:abc\"}]}]}\n}\n" in
  match strip_hook_json only ~marker:"fennec-fastlane:abc" with
  | Ok (json, true) -> contains json "\"model\"" && not (contains json "PostToolUse") && not (contains json "\"hooks\"")
  | _ -> false

(* the idempotent installer Claude + Codex share. Writes a fresh file when none exists; otherwise
   merges (replacing a stale fennec entry, preserving everything else). *)
(* Idempotently install ONE (event, command) entry into a nested-JSON hooks file, preserving every
   other key and hook. Adapters call it once per event (PreToolUse mark, then PostToolUse hook) on the
   same file; each merge replaces only its own marked entry and keeps the other's. *)
let install_json_file ?timeout ~harness_id ~path ~event ?matcher ~command () =
  let old = Option.value (read_file path) ~default:"" in
  let merged =
    if String.trim old <> "" then merge_hook_json ?timeout old ~event ?matcher ~command ~marker
    else Ok (hook_json ?timeout ~event ?matcher ~command ())
  in
  match merged with
  | Error message -> { harness = harness_id; path; changed = false; message }
  | Ok next ->
    let changed = String.trim old <> String.trim next in
    if changed then write_file path next;
    { harness = harness_id; path; changed;
      message = (if changed then "hook config installed; preserved existing settings" else "hook config already installed") }

let uninstall_json_file ~harness_id ~path =
  match read_file path with
  | None -> { harness = harness_id; path; changed = false; message = "nothing to remove (no config)" }
  | Some text -> (
    match strip_hook_json text ~marker with
    | Error message -> { harness = harness_id; path; changed = false; message }
    | Ok (_, false) -> { harness = harness_id; path; changed = false; message = "no fennec hook present" }
    | Ok (next, true) ->
      write_file path next;
      { harness = harness_id; path; changed = true; message = "fennec hook removed; preserved existing settings" })

(* ── script-file kit (Cline) ──────────────────────────────────────────────────────────────────────
   Cline installs hooks as EXECUTABLE SCRIPT FILES named by the event (PreToolUse, PostToolUse) in a
   hooks dir — not entries in a JSON/TOML config. We write a tiny shell wrapper that execs [command];
   the marker comment identifies ours for idempotent re-install + precise removal, and lets us REFUSE
   to clobber a user's own same-named hook. *)
let install_script_file ~harness_id ~path ~command =
  let body = "#!/bin/sh\n# " ^ marker ^ "\nexec " ^ command ^ "\n" in
  match read_file path with
  | Some existing when not (contains existing marker) ->
    { harness = harness_id; path; changed = false; message = "left your existing hook untouched (not ours)" }
  | Some existing when existing = body -> { harness = harness_id; path; changed = false; message = "hook script already installed" }
  | _ ->
    write_file path body;
    (try Unix.chmod path 0o755 with _ -> ());
    { harness = harness_id; path; changed = true; message = "hook script installed" }

let%test "script-file install writes an exec wrapper + marker; refuses a non-ours file" =
  let dir = Filename.concat (Filename.get_temp_dir_name ()) ("fennec-script-" ^ string_of_int (Unix.getpid ())) in
  mkdir_p dir;
  let p = Filename.concat dir "PostToolUse" in
  Fun.protect ~finally:(fun () -> Dirs.remove_tree dir)
    (fun () ->
      let r = install_script_file ~harness_id:"cline" ~path:p ~command:"x # fennec-fastlane" in
      let ours = match read_file p with Some b -> contains b marker && contains b "exec x" | None -> false in
      write_file (Filename.concat dir "Other") "#!/bin/sh\necho hi\n";
      let refused = (install_script_file ~harness_id:"cline" ~path:(Filename.concat dir "Other") ~command:"y # fennec-fastlane").changed = false in
      r.changed && ours && refused)

let uninstall_script_file ~harness_id ~path =
  match read_file path with
  | Some existing when contains existing marker ->
    (try Sys.remove path with _ -> ());
    { harness = harness_id; path; changed = true; message = "fennec hook script removed" }
  | Some _ -> { harness = harness_id; path; changed = false; message = "left your existing hook untouched (not ours)" }
  | None -> { harness = harness_id; path; changed = false; message = "no fennec hook present" }

(* ── Cursor JSON kit ──────────────────────────────────────────────────────────────────────────────
   ~/.cursor/hooks.json is {"version":1,"hooks":{<event>:[{command, matcher}]}} — a FLATTER entry than
   Claude's nested {matcher, hooks:[{type, command}]}, plus a top-level version. Removal reuses the
   generic {!strip_hook_json} (it just drops marked entries from each event's array, leaving version). *)
let cursor_merge text ~event ~matcher ~command ~marker =
  let open Yojson.Basic in
  let base = match from_string text with `Assoc f -> f | _ -> [] | exception _ -> [] in
  let hooks_fields = match List.assoc_opt "hooks" base with Some (`Assoc xs) -> xs | _ -> [] in
  let current = match List.assoc_opt event hooks_fields with Some (`List xs) -> xs | _ -> [] in
  let kept = List.filter (fun e -> not (contains (to_string e) marker)) current in
  let entry = `Assoc [ ("command", `String command); ("matcher", `String matcher) ] in
  let hooks_fields = assoc_replace event (`List (kept @ [ entry ])) hooks_fields in
  let base = assoc_replace "version" (`Int 1) (assoc_replace "hooks" (`Assoc hooks_fields) base) in
  pretty_to_string (`Assoc base) ^ "\n"

let%test "cursor merge writes version:1 + a flat command/matcher entry, append-safe" =
  let j = cursor_merge "" ~event:"postToolUse" ~matcher:"Write" ~command:"c # fennec-fastlane" ~marker:"fennec-fastlane" in
  contains j "\"version\": 1" && contains j "\"postToolUse\"" && contains j "\"matcher\": \"Write\"" && contains j "\"command\""

let install_cursor_json ~harness_id ~path ~event ~matcher ~command =
  let old = Option.value (read_file path) ~default:"" in
  let next = cursor_merge old ~event ~matcher ~command ~marker in
  let changed = String.trim old <> String.trim next in
  if changed then write_file path next;
  { harness = harness_id; path; changed;
    message = (if changed then "hook config installed; preserved existing settings" else "hook config already installed") }

(* Empty feedback (no live dev server / inert edit) renders to nothing for the harnesses that treat an
   empty stdout as a no-op (Claude, Codex, Gemini, Vibe, Cursor). Cline needs a JSON object, so it gets
   "{}" instead (see {!render_cline}). render_feedback is the single per-harness output step. *)

(* Claude + Codex + Gemini share the camelCase shape. [event] is the harness's own event name (e.g.
   "PostToolUse" for Claude, "AfterTool" for Gemini), echoed back from the payload. *)
let render_camel ~event ~text =
  if String.trim text = "" then ""
  else "{\"hookSpecificOutput\":{\"hookEventName\":" ^ json_escape event ^ ",\"additionalContext\":" ^ json_escape text ^ "}}"

let%test "render_camel wraps text as hookSpecificOutput.additionalContext" =
  let j = render_camel ~event:"PostToolUse" ~text:"build ok" in
  contains j "\"hookSpecificOutput\"" && contains j "\"additionalContext\":\"build ok\"" && contains j "\"PostToolUse\""

(* Cline: a [contextModification] string, injected as a <hook_context> block. Cline keys hooks by the
   script's FILE name, so [event] is unused. It needs a JSON object on stdout — "{}" is the no-op. *)
let render_cline ~event:_ ~text =
  if String.trim text = "" then "{}" else "{\"contextModification\":" ^ json_escape text ^ "}"

(* Cursor: a flat snake_case [additional_context]. (Cursor drops this on the floor as of 2026-06 — a
   confirmed bug — but it's the documented shape, so the adapter lights up the day they fix it.) *)
let render_cursor ~event:_ ~text =
  if String.trim text = "" then "" else "{\"additional_context\":" ^ json_escape text ^ "}"

let%test "render_camel/cline/cursor are empty-safe and carry the verdict" =
  render_camel ~event:"AfterTool" ~text:"" = "" && render_cursor ~event:"x" ~text:"" = ""
  && render_cline ~event:"x" ~text:"" = "{}"
  && contains (render_camel ~event:"AfterTool" ~text:"build ok") "\"additionalContext\":\"build ok\""
  && contains (render_cline ~event:"x" ~text:"build ok") "\"contextModification\":\"build ok\""
  && contains (render_cursor ~event:"x" ~text:"build ok") "\"additional_context\":\"build ok\""
