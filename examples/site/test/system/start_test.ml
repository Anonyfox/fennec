(* What `fennec dev` says before it serves, and what it leaves behind when it is stopped before that. *)

module S = Hunt.System

let%system "a start tells a person what it does and how long, and a pipe only that it is ready" = fun sb ->
  let dev = Fennec_e2e.dev sb ~input:Terminal in
  S.wait_output dev ~timeout:10. "reading the project";
  S.wait_output dev ~timeout:180. "building";
  Fennec_e2e.ready dev;
  S.signal dev Sys.sigint;
  ignore (S.wait_exit dev ());
  S.check "said at its end" (S.contains (S.output dev) "stopped");
  let quiet = Fennec_e2e.dev sb in
  Fennec_e2e.ready quiet;
  S.check "no line about work, no escape" (not (S.contains (S.output quiet) "building" || S.contains (S.output quiet) "\027"))

let%system "stopped before it has built, it leaves no program and no file" = fun sb ->
  S.write sb "tmp/.keep" "";
  let tmp = Filename.concat (S.dir sb) "tmp" in
  let dev = Fennec_e2e.dev sb ~input:Terminal ~env:[ ("TMPDIR", tmp) ] in
  S.wait_output dev ~timeout:180. "building";
  S.signal dev Sys.sigint;
  ignore (S.wait_exit dev ());
  S.check "its programs have ended" ((S.run_cmd sb [ "pgrep"; "-g"; string_of_int (S.pid dev) ]).output = "");
  S.check "its files are gone" (Sys.readdir tmp = [| ".keep" |])
