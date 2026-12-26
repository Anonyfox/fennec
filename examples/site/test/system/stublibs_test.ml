(* A C library that came while nothing watched: a dependency's new version has one more, and the next `fennec dev`
   builds it before it starts the server. The bytecode server loads it when it starts, so its folder has to be looked for
   after that build, not before. In a project of its own, of a few lines: it builds in a second. Temporary files go beside
   it, for in it dune would take them for edits. *)

module E2e = Fennec_e2e.Make (Hunt)
module S = Hunt.System

let ( / ) = Filename.concat

(* found by its call of [Fennec.serve], like any server; this one says a number and waits *)
let server number =
  Printf.sprintf "module Fennec = struct let serve n = Printf.printf \"served %%d\\n%%!\" n; Unix.sleep 600 end\nlet () = Fennec.serve (%s)\n" number

let dune libraries =
  Printf.sprintf "(executable (name server) (modes byte) (modules server) (libraries %s))\n(alias (name dev) (deps server.bc))\n" libraries

let%system "a C library that came while nothing watched is found at the next start" = fun sb ->
  let write name = S.write sb ("app" / name) in
  let dev () = S.spawn sb ~env:[ ("TMPDIR", S.dir sb) ] ~cwd:(S.dir sb / "app") [ E2e.fennec (); "dev"; "--port"; string_of_int (S.free_port sb) ] in
  write "dune-project" "(lang dune 3.17)\n";
  write "dune" (dune "unix");
  write "server.ml" (server "1");
  let without = dev () in
  S.wait_output without ~timeout:60.0 "served 1";
  S.signal without Sys.sigint;
  ignore (S.wait_exit without ());

  write "tick/dune" "(library (name tick) (foreign_stubs (language c) (names tick_stubs)))\n";
  write "tick/tick.ml" "external count : unit -> int = \"tick_count\"\n";
  write "tick/tick_stubs.c" "#include <caml/mlvalues.h>\nvalue tick_count(value unit) { (void)unit; return Val_int(42); }\n";
  write "dune" (dune "unix tick");
  write "server.ml" (server "Tick.count ()");
  S.wait_output (dev ()) ~timeout:60.0 "served 42"
