(* `fennec agent mark` typed by hand tells the last event at once. Only the hook (--quiet) has a caller that sends something
   and then closes its end: a terminal never does. *)

let () =
  let fennec = Sys.argv.(1) and dir = Filename.temp_dir "fennec-mark" "" in
  let open_input, _never_closed = Unix.pipe ~cloexec:true () and out, theirs = Unix.pipe ~cloexec:true () in
  let pid = Unix.create_process fennec [| fennec; "agent"; "mark"; "--dir"; dir |] open_input theirs Unix.stderr in
  Unix.close theirs;
  let told =
    match Unix.select [ out ] [] [] 20. with
    | [], _, _ -> Unix.kill pid Sys.sigkill; "nothing for 20 s"
    | _ -> String.trim (In_channel.input_all (Unix.in_channel_of_descr out))
  in
  ignore (Unix.waitpid [] pid);
  Fennec_fastlane.Dirs.remove_tree dir;
  if told <> "0" then (Printf.printf "FAIL  fennec agent mark, by hand, in a project without events: %s\n" told; exit 1);
  print_endline "fennec agent mark waits for no input: OK"
