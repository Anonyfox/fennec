(* A file for each block, which the system holds for a process as long as that lives: a run that is killed leaves nothing behind. *)

let folder = lazy (
  let folder = Filename.concat (Filename.get_temp_dir_name ()) (Printf.sprintf "fennec-ports-%d" (Unix.getuid ())) in
  (try Unix.mkdir folder 0o700 with Unix.Unix_error (EEXIST, _, _) -> ());
  folder)

let alone ~waiting run = Fennec_dev.Build_dir.alone (Lazy.force folder) ~waiting run

(* kept open, for closing one lets go of it *)
let ours : (int, Unix.file_descr) Hashtbl.t = Hashtbl.create 8

let hold port =
  Hashtbl.mem ours port
  ||
  let file = Unix.openfile (Filename.concat (Lazy.force folder) (string_of_int port)) [ O_CREAT; O_RDWR; O_CLOEXEC ] 0o600 in
  match Unix.lockf file F_TLOCK 0 with
  | () -> Hashtbl.replace ours port file; true
  | exception Unix.Unix_error _ -> Unix.close file; false

let answers port =
  let socket = Unix.socket ~cloexec:true PF_INET SOCK_STREAM 0 in
  Fun.protect ~finally:(fun () -> Unix.close socket) (fun () ->
      match Unix.connect socket (ADDR_INET (Unix.inet_addr_loopback, port)) with () -> true | exception Unix.Unix_error _ -> false)

let block ~exe port = hold port && not (answers port && Fennec_dev.Port.foreign_holder ~exe port <> None)

let%test "a port at which another program answers is not for us, and a free one is" =
  let other = Unix.socket ~cloexec:true PF_INET SOCK_STREAM 0 in
  Unix.bind other (ADDR_INET (Unix.inet_addr_loopback, 0));
  Unix.listen other 1;
  let port = match Unix.getsockname other with ADDR_INET (_, port) -> port | ADDR_UNIX _ -> assert false in
  let while_it_runs = answers port in
  Unix.close other;
  while_it_runs && not (answers port)
