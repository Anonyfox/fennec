(* A C library that came while nothing watched: a dependency's new version has one more, and the next `fennec dev`
   builds it before it starts the server. The bytecode server loads it when it starts, so its folder has to be looked for
   after that build, not before. In a project of its own, of a few lines: it builds in a second. *)

module S = Hunt.System

(* found by its call of [Fennec.serve], like any server; this one says a number and waits *)
let server number =
  Printf.sprintf "module Fennec = struct let serve n = Printf.printf \"served %%d\\n%%!\" n; Unix.sleep 600 end\nlet () = Fennec.serve (%s)\n" number

let dune libraries =
  Printf.sprintf "(executable (name server) (modes byte) (modules server) (libraries %s))\n(alias (name dev) (deps server.bc))\n" libraries

let%system "a C library that came while nothing watched is found at the next start" = fun sb ->
  let dev () = S.spawn sb ~env:[ ("TMPDIR", S.dir sb) ] [ Fennec_e2e.fennec (); "dev"; "--port"; string_of_int (S.free_port sb) ] in
  S.write sb "dune-project" "(lang dune 3.17)\n";
  S.write sb "dune" (dune "unix");
  S.write sb "server.ml" (server "1");
  let without = dev () in
  S.wait_output without ~timeout:60.0 "served 1";
  S.signal without Sys.sigint;
  ignore (S.wait_exit without ());

  S.write sb "tick/dune" "(library (name tick) (foreign_stubs (language c) (names tick_stubs)))\n";
  S.write sb "tick/tick.ml" "external count : unit -> int = \"tick_count\"\n";
  S.write sb "tick/tick_stubs.c" "#include <caml/mlvalues.h>\nvalue tick_count(value unit) { (void)unit; return Val_int(42); }\n";
  S.write sb "dune" (dune "unix tick");
  S.write sb "server.ml" (server "Tick.count ()");
  S.wait_output (dev ()) ~timeout:60.0 "served 42"
