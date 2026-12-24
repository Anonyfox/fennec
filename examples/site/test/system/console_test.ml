(* `fennec console`: as a script uses it, as somebody at a terminal does, and beside the dev server. *)

module S = Hunt.System

let ( / ) = Filename.concat

(* a temporary folder of the scenario's own, to see what stays in it, and a database *)
let own sb =
  let temporary = S.dir sb / "tmp" in
  Unix.mkdir temporary 0o755;
  (temporary, [ ("TMPDIR", temporary); ("MONGO_URL", "burrow://" ^ (S.dir sb / "db?nosync")) ])

(* The folder's name may be too long for a socket, which then lies elsewhere: so the console says where. *)
let where_it_listens = {|print_endline ("at " ^ Sys.getenv "FENNEC_CONSOLE_SOCK" ^ ".")|}

let listened said =
  ignore (Str.search_forward (Str.regexp "at \\(/.*\\.sock\\)\\.") said 0);
  Str.matched_group 1 said

let is_gone socket = not (Sys.file_exists socket || Sys.file_exists (Filename.remove_extension socket ^ ".log"))

let%system "a phrase is answered by the app, and nothing stays behind" = fun sb ->
  let temporary, env = own sb in
  let console phrase = [ Fennec_e2e.fennec (); "console"; "--eval"; phrase ] in
  let said = S.succeed sb ~cwd:(Fennec_e2e.app_dir () / "web") ~env ~timeout:300. (console "print_endline \"counted\"; Site_info.codec |> ignore; 6 * 7") in
  S.check "it is typed and evaluated, and what it prints comes first" (S.contains said "counted\n- : int = 42");
  let socket = listened (S.succeed sb ~cwd:(Fennec_e2e.app_dir ()) ~env ~timeout:300. (console where_it_listens)) in
  let refused = S.refuse sb ~cwd:(Fennec_e2e.app_dir ()) ~env ~code:1 (console "6 * \"7\"") in
  S.check "a mistake is told" (S.contains refused "This constant has type string");
  S.check "no socket, no log, no file of the app" (is_gone socket && Sys.readdir temporary = [||])

let%system "at a terminal a phrase is seen at work, and Ctrl-C ends one that never would" = fun sb ->
  let temporary, env = own sb in
  let console = S.spawn sb ~input:Terminal ~cwd:(Fennec_e2e.app_dir ()) ~env [ Fennec_e2e.fennec (); "console" ] in
  S.wait_output console ~timeout:300. "\u{bb}";
  S.send console "Printf.printf \"%d rows\\n%!\" (6 * 7); while true do () done;;\r";
  S.wait_output console "42 rows";
  S.send console "\003";
  S.wait_output console "Interrupted.";
  S.send console "6 * 7;;\r";
  S.wait_output console "- : int = 42";
  S.send console "\004";
  S.check "Ctrl-D ends it" (S.wait_exit console () = WEXITED 0);
  S.check "no socket, no log, no file of the app" (Sys.readdir temporary = [||])

let%system "one whose terminal was killed leaves nothing behind either" = fun sb ->
  let _, env = own sb in
  let console = S.spawn sb ~input:Terminal ~cwd:(Fennec_e2e.app_dir ()) ~env [ Fennec_e2e.fennec (); "console" ] in
  S.wait_output console ~timeout:300. "\u{bb}";
  S.send console (where_it_listens ^ ";;\r");
  S.wait_output console ".sock.";
  let socket = listened (S.output console) in
  S.check "it has a socket and a log" (Sys.file_exists socket && not (is_gone socket));
  S.signal console Sys.sigkill;
  S.wait_until ~timeout:20. (fun () -> is_gone socket)

let%system "beside the dev server it leaves the port for mongosh to the server, and says when its code is old" = fun sb ->
  let port = S.free_port sb in
  let address = Printf.sprintf "burrow://localhost:%d%s?nosync" port (S.dir sb / "db") in
  let dev = Fennec_e2e.dev sb ~args:[ "--console" ] ~env:[ ("MONGO_URL", address) ] ~input:Terminal in
  Fennec_e2e.ready dev;
  S.wait_output dev "console ready";
  S.wait_until (fun () -> S.port_open port);
  S.check "the server has the port" (not (S.contains (S.output dev) "NOT started"));
  S.send dev "6 * 7;;\r";
  S.wait_output dev "- : int = 42";
  S.with_edit sb (Fennec_e2e.app_dir () / "server.ml") (fun text -> text ^ "\nlet _ = Sys.opaque_identity 1\n") (fun () ->
      S.wait_output dev "the console still has the code from before this change")
