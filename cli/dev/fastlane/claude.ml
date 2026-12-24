(* Claude Code adapter. A PostToolUse hook matching the edit tools, written into the user-global
   ~/.claude/settings.json (merge-safe). The reference harness: its camelCase
   hookSpecificOutput.additionalContext is the injection shape Codex copied, so both reuse it. *)

let settings_path () = Filename.concat (Filename.concat (Harness.home ()) ".claude") "settings.json"

let adapter : Harness.t =
  { id = "claude";
    detect =
      (fun () ->
        Harness.getenv "CLAUDECODE" <> None
        || Harness.getenv "CLAUDE_CODE" <> None
        || Harness.getenv "CLAUDE_CODE_ENTRYPOINT" <> None
        || Harness.getenv "CLAUDE_SESSION_ID" <> None);
    installed = (fun () -> Sys.file_exists (Filename.concat (Harness.home ()) ".claude"));
    install =
      (fun () ->
        (* the edit tools, and Bash: a shell run that writes (sed, a heredoc, a checkout) gets its verdict;
           a read-only one is silent within the react window (see {!Journal.tool_kind}) *)
        let path = settings_path () and matcher = "Edit|Write|MultiEdit|Bash" in
        let pre = Harness.install_json_file ~harness_id:"claude" ~path ~event:"PreToolUse" ~matcher ~command:(Harness.mark_command ()) () in
        let post = Harness.install_json_file ~harness_id:"claude" ~path ~event:"PostToolUse" ~matcher ~command:(Harness.agent_command ~harness_id:"claude") () in
        (* the turn-end gate: Stop takes no matcher *)
        let stop = Harness.install_json_file ~harness_id:"claude" ~path ~event:"Stop" ~command:(Harness.stop_command ~harness_id:"claude") () in
        { post with changed = pre.changed || post.changed || stop.changed });
    uninstall = (fun () -> Harness.uninstall_json_file ~harness_id:"claude" ~path:(settings_path ()));
    render_feedback = Harness.render_camel;
    (* Claude's Stop hook: {"decision":"block","reason":…} keeps the turn going with the reason *)
    render_stop = Some (fun reason -> Yojson.Basic.to_string (`Assoc [ ("decision", `String "block"); ("reason", `String reason) ]))
  }

let%test "install wires pre + post + a matcher-less Stop gate; uninstall leaves nothing (temp home) [budget 250ms: writes a home folder]" =
  let home = Filename.concat (Filename.get_temp_dir_name ()) (Printf.sprintf "fennec-claude-%d-%d" (Unix.getpid ()) (Random.bits ())) in
  Fun.protect ~finally:(fun () -> Dirs.remove_tree home) @@ fun () ->
  Dirs.with_home home @@ fun () ->
  ignore (adapter.install ());
  let settings = Option.value (Harness.read_file (settings_path ())) ~default:"" in
  let stop_entry =
    match Yojson.Basic.from_string settings with
    | `Assoc kv -> ( match List.assoc_opt "hooks" kv with Some (`Assoc h) -> List.assoc_opt "Stop" h | _ -> None)
    | _ -> None
  in
  let ok_install =
    match stop_entry with
    | Some (`List [ `Assoc entry ]) ->
      (not (List.mem_assoc "matcher" entry)) && Harness.contains (Yojson.Basic.to_string (`Assoc entry)) "agent stop --harness claude"
    | _ -> false
  in
  ignore (adapter.uninstall ());
  let after = Option.value (Harness.read_file (settings_path ())) ~default:"" in
  ok_install && Harness.contains settings "PreToolUse" && Harness.contains settings "PostToolUse"
  && not (Harness.contains after "fennec-fastlane")

let%test "the stop output is Claude's block decision with the reason" =
  match adapter.render_stop with
  | Some render -> render "fix a.ml" = {|{"decision":"block","reason":"fix a.ml"}|}
  | None -> false
