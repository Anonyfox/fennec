(* The port for mongosh is somebody else's: the app has its data all the same, and says in words why there is none. *)

let dir = Filename.temp_dir "fennec-taken-port" ""

(* what [f] writes to stderr, and what it returns *)
let hearing f =
  let file, out = Filename.open_temp_file "stderr" "" and before = Unix.dup Unix.stderr in
  Unix.dup2 (Unix.descr_of_out_channel out) Unix.stderr;
  let v = Fun.protect f ~finally:(fun () -> flush stderr; Unix.dup2 before Unix.stderr; Unix.close before; close_out out) in
  let said = In_channel.with_open_bin file In_channel.input_all in
  Sys.remove file;
  (v, said)

let () =
  let taken = Unix.socket PF_INET SOCK_STREAM 0 in
  Unix.bind taken (ADDR_INET (Unix.inet_addr_loopback, 0));
  Unix.listen taken 1;
  let port = match Unix.getsockname taken with ADDR_INET (_, port) -> port | ADDR_UNIX _ -> assert false in
  Unix.putenv "MONGO_URL" (Printf.sprintf "burrow://127.0.0.1:%d%s/app" port dir);
  Eio_main.run @@ fun env ->
  let (), said =
    hearing @@ fun () ->
    Eio.Switch.run @@ fun sw ->
    Fennec_data.boot ~sw ~net:(Eio.Stdenv.net env) ();
    let dens = Fennec_data.collection ~name:"dens" () in
    ignore (Fennec_data.insert dens (Bson.doc [ ("_id", Bson.str "a") ]));
    Hunt_unit.check "it has its data" (Fennec_data.count dens (Bson.doc []) = 1)
  in
  Unix.close taken;
  Hunt_unit.check_eq "why there is no port" ~show:Fun.id
    ~expected:(Printf.sprintf "[fennec] no port for mongosh at 127.0.0.1:%d: another program has it\n" port) ~got:said
