(* Cursor adapter. Cursor's ~/.cursor/hooks.json is `{version:1, hooks:{<event>:[{command, matcher}]}}`
   — a FLATTER entry than Claude's nested shape — so it gets its own installer
   ({!Harness.install_cursor_json}); removal reuses the generic strip ({!Harness.uninstall_json_file}).
   Events: `preToolUse` (mark) + `postToolUse` (hook), matched against the tool TYPE (`Write` for file
   edits). The injected field is flat snake_case `additional_context` ({!Harness.render_cursor}).
   User-global hooks need no per-workspace trust step, and Cursor's payload carries `cwd`, so multi-
   project resolution works out of the box.

   ⚠️ As of 2026-06 Cursor ACCEPTS + logs `additional_context` from postToolUse but does NOT surface it
   to the model (confirmed Cursor bug, ticket reopened). We install the documented shape anyway so the
   fastlane lights up the day they fix it — no adapter change will be needed. *)

let hooks_path () = Filename.concat (Filename.concat (Harness.home ()) ".cursor") "hooks.json"

(* Cursor's file-edit tool type is `Write`; the matcher is a regex over the tool type name. *)
(* Cursor reports shell runs through its own before/afterShellExecution events, not this tool hook *)
let matcher = "Write"

let adapter : Harness.t =
  { id = "cursor";
    detect = (fun () -> Harness.getenv "CURSOR_TRACE_ID" <> None || Harness.getenv "CURSOR" <> None);
    installed = (fun () -> Sys.file_exists (Filename.concat (Harness.home ()) ".cursor"));
    install =
      (fun () ->
        let path = hooks_path () in
        let pre = Harness.install_cursor_json ~harness_id:"cursor" ~path ~event:"preToolUse" ~matcher ~command:(Harness.mark_command ()) in
        let post = Harness.install_cursor_json ~harness_id:"cursor" ~path ~event:"postToolUse" ~matcher ~command:(Harness.agent_command ~harness_id:"cursor") in
        (* the turn-end gate: Cursor matches a stop hook against the value "Stop" *)
        let stop = Harness.install_cursor_json ~harness_id:"cursor" ~path ~event:"stop" ~matcher:"Stop" ~command:(Harness.stop_command ~harness_id:"cursor") in
        { post with changed = pre.changed || post.changed || stop.changed });
    uninstall = (fun () -> Harness.uninstall_json_file ~harness_id:"cursor" ~path:(hooks_path ()));
    render_feedback = Harness.render_cursor;
    (* Cursor's stop: a non-empty [followup_message] is submitted as the next user message (Cursor's own
       loop_limit, default 5, caps it on top of our once-per-verdict gate) *)
    render_stop = Some (fun reason -> Yojson.Basic.to_string (`Assoc [ ("followup_message", `String reason) ]))
  }

let%test "install adds a stop gate next to pre + post; uninstall leaves nothing; output is a followup_message" =
  let home = Filename.concat (Filename.get_temp_dir_name ()) (Printf.sprintf "fennec-cursor-%d-%d" (Unix.getpid ()) (Random.bits ())) in
  Fun.protect ~finally:(fun () -> Dirs.remove_tree home) @@ fun () ->
  Dirs.with_home home @@ fun () ->
  ignore (adapter.install ());
  let hooks = Option.value (Harness.read_file (hooks_path ())) ~default:"" in
  ignore (adapter.uninstall ());
  let after = Option.value (Harness.read_file (hooks_path ())) ~default:"" in
  Harness.contains hooks "\"stop\"" && Harness.contains hooks "agent stop --harness cursor"
  && Harness.contains hooks "preToolUse" && Harness.contains hooks "postToolUse"
  && (not (Harness.contains after "fennec-fastlane"))
  && (match adapter.render_stop with Some r -> r "fix a.ml" = {|{"followup_message":"fix a.ml"}|} | None -> false)
