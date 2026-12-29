(* What `fennec dev` says before it serves, and what it leaves behind when it is stopped before that. *)

module E2e = Fennec_e2e.Make (Hunt)
module S = Hunt.System

let%system "a start tells a person what it does and how long, and a pipe only that it is ready" = fun sb ->
  let dev = E2e.dev sb ~input:Terminal in
  S.wait_output dev ~timeout:10. "reading the project";
  E2e.ready dev;
  (* it builds only what the last one has not, and a server that is there at once is not told *)
  S.check "it says what it is at" (List.exists (S.contains (S.output dev)) [ "building"; "compiling"; "starting the server" ]);
  S.signal dev Sys.sigint;
  ignore (S.wait_exit dev ());
  S.check "said at its end" (S.contains (S.output dev) "stopped");
  let quiet = E2e.dev sb in
  E2e.ready quiet;
  S.check "no line about work, no escape" (not (S.contains (S.output quiet) "starting the server" || S.contains (S.output quiet) "\027"))

let%system "stopped before it has built, it leaves no program and no file" = fun sb ->
  let dev = E2e.dev sb ~input:Terminal in
  S.wait_output dev ~timeout:180. "reading the project";
  S.signal dev Sys.sigint;
  ignore (S.wait_exit dev ());
  (* a compiler that was told to end needs a moment for it *)
  S.wait_until ~timeout:3. (fun () -> (S.run_cmd sb [ "pgrep"; "-g"; string_of_int (S.pid dev) ]).output = "");
  S.check "its files are gone" (Sys.readdir (Filename.concat (S.dir sb) "tmp") = [||])
