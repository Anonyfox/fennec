(* A library in C that comes while the app runs: the parent of its servers has everything loaded that there was, and OCaml looks for such a library only in folders that it was told of.
   In a project of its own. Temporary files go beside it, for in it dune would take them for edits. *)

module E2e = Fennec_e2e.Make (Hunt)
module S = Hunt.System

let ( / ) = Filename.concat
let stubs number = Printf.sprintf "#include <caml/mlvalues.h>\nvalue tick_count(value unit) { (void)unit; return Val_int(%d); }\n" number

let%system "a library in C serves without another start, and so does a change in it" = fun sb ->
  let { Installed.fennec; env } = Installed.here sb in
  let env = ("TMPDIR", S.dir sb) :: env in
  ignore (S.succeed sb ~env [ fennec; "new"; "clock" ]);
  let port = S.free_port sb in
  let dev = S.spawn sb ~env ~cwd:(S.dir sb / "clock") [ fennec; "dev"; "--port"; string_of_int port ] in
  Fun.protect ~finally:(fun () -> S.signal dev Sys.sigint; ignore (S.wait_exit dev ())) @@ fun () ->
  E2e.ready ~timeout:240. dev;
  let write name = S.write sb ("clock" / name) in
  let serves number = S.wait_until ~timeout:60. (fun () -> (S.request port "/ticks").body = number) in
  write "vendor/tick/dune" "(library (name tick) (foreign_stubs (language c) (names tick_stubs)))\n";
  write "vendor/tick/tick.ml" "external count : unit -> int = \"tick_count\"\n";
  write "vendor/tick/tick_stubs.c" (stubs 42);
  write "web/apps/main/ticks.ml" "let access = public\nlet get ~conn () = Conn.text conn (string_of_int (Tick.count ()))\n";
  write "dune" (Str.replace_first (Str.regexp_string "(libraries)") "(libraries tick)" (S.read sb "clock/dune"));
  serves "42";
  write "vendor/tick/tick_stubs.c" (stubs 43);
  serves "43"
