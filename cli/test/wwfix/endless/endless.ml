let () =
  let tell pid = Out_channel.with_open_bin (Sys.getenv "WWFIX_PID") (fun file -> output_string file (string_of_int pid)) in
  print_endline "begun";
  if Sys.getenv_opt "WWFIX_LEAVES" = Some "a program" then
    (* which holds what the module writes to open *)
    tell (Unix.create_process "sleep" [| "sleep"; "60" |] Unix.stdin Unix.stdout Unix.stderr)
  else begin
    tell (Unix.getpid ());
    while true do
      ignore (Sys.opaque_identity 1)
    done
  end
