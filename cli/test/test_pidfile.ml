(* A recorded pid that has been given to somebody else's process meanwhile is not killed: only the file goes. *)

module P = Fennec_dev.Pidfile

let fails = ref 0
let check name c = if c then Printf.printf "  ok   %s\n" name else (incr fails; Printf.printf "  FAIL %s\n" name)

let () =
  let dir = Filename.temp_file "fennec_reap" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  Out_channel.with_open_bin (Filename.concat dir "dune-project") (fun out -> output_string out "(lang dune 3.0)\n");
  Unix.mkdir (Filename.concat dir "_build") 0o755;
  let pid = Unix.create_process "sleep" [| "sleep"; "30" |] Unix.stdin Unix.stdout Unix.stderr in
  P.record (P.path_for ~root:dir) [ pid ];
  P.reap_stale ~cwd:dir;
  check "an unrelated recycled pid (sleep) is NOT killed" (try Unix.kill pid 0; true with _ -> false);
  check "the stale pidfile is removed" (not (Sys.file_exists (P.path_for ~root:dir)));
  (try Unix.kill pid Sys.sigkill with _ -> ());
  (try ignore (Unix.waitpid [] pid) with _ -> ());
  (try Sys.remove (Filename.concat dir "dune-project") with _ -> ());
  (try Unix.rmdir (Filename.concat dir "_build") with _ -> ());
  (try Unix.rmdir dir with _ -> ());
  if !fails = 0 then print_endline "all Pidfile tests passed." else (Printf.printf "%d FAILED\n" !fails; exit 1)
