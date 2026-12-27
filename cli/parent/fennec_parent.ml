(* The parent of all servers and test runs of [fennec dev]. It has loaded the framework and the packages of an app once, and has the app's own modules
   linked. For each server and each run it makes a copy of itself, which takes a millisecond, and that one runs them: no program is linked, and none is started. After a
   change only what has changed is linked again.

   It knows neither Fennec nor hunt nor any app. [fennec] carries this file, and compiles it with the compiler of the project. *)

open Fennec_parent_words

(* what outlives a program that starts [Again]; of a socket that is its number *)
type kept = { line : Unix.file_descr; sockets : ((Unix.sockaddr * bool) * Unix.file_descr) list; answers : string option; forks : (int * int) list }

(* At first the line is the input, and later a pipe with this. An argument would be one of the server's. *)
let kept : kept =
  match (Unix.fstat Unix.stdin).st_kind with
  | S_FIFO -> hear Unix.stdin
  | _ -> { line = Unix.dup Unix.stdin; sockets = []; answers = None; forks = [] }

let line = kept.line
let ended, ends = Unix.pipe ~cloexec:true ()
let forks : (int, int) Hashtbl.t = Hashtbl.of_seq (List.to_seq kept.forks)
let sockets_held = ref kept.sockets
let answers = ref kept.answers
let () = List.iter Unix.set_close_on_exec (line :: List.map snd kept.sockets)

(* the parts of OCaml itself that this program is linked with *)
let is_here file = List.mem (Filename.basename file) [ "stdlib.cma"; "unix.cma"; "threads.cma" ]

let load files =
  match List.iter Fennec_linker.load (List.filter (fun file -> not (is_here file)) files) with
  | () -> Gc.compact (); None
  | exception Fennec_linker.Does_not_fit why -> Some why

let listen places =
  let keep, others = List.partition (fun (place, _) -> List.mem place places) !sockets_held in
  List.iter (fun (_, socket) -> Unix.close socket) others;
  let open_ ((address, only_ipv6) as place) =
    let socket = Unix.socket ~cloexec:true (Unix.domain_of_sockaddr address) Unix.SOCK_STREAM 0 in
    match
      Unix.setsockopt socket SO_REUSEADDR true;
      (* the first server has opened it itself, and is still there *)
      Unix.setsockopt socket SO_REUSEPORT true;
      (match address with ADDR_INET (host, _) when Unix.is_inet6_addr host -> Unix.setsockopt socket IPV6_ONLY only_ipv6 | _ -> ());
      Unix.bind socket address;
      Unix.listen socket 1024
    with
    | () -> Some (place, socket)
    (* the server tries by itself, and says what is wrong *)
    | exception Unix.Unix_error _ -> Unix.close socket; None
  in
  sockets_held := keep @ List.filter_map (fun place -> if List.mem_assoc place keep then None else open_ place) places

external number_of : Unix.file_descr -> int = "%identity"

let held () =
  let one ((address, _), socket) = match address with Unix.ADDR_INET (_, port) -> Some (Printf.sprintf "%d=%d" port (number_of socket)) | ADDR_UNIX _ -> None in
  String.concat "," (List.filter_map one !sockets_held)

(* ---- in a fork ---- *)

let call address =
  let line = Unix.socket ~cloexec:true PF_UNIX SOCK_STREAM 0 in
  (* whoever asked for it is gone meanwhile *)
  (try Unix.connect line (ADDR_UNIX address) with Unix.Unix_error _ -> Unix._exit 0);
  line

let speak_to_who_asked number =
  let line = call (Unix.getenv address) in
  let name = string_of_int number ^ "\n" in
  ignore (Unix.write_substring line name 0 (String.length name));
  List.iter (Unix.dup2 ~cloexec:false line) [ Unix.stdout; Unix.stderr ];
  Unix.close line

let fail code why = prerr_string why; exit code

let run_the_app pieces =
  match Fennec_linker.check pieces; Fennec_linker.run pieces with
  | () -> ()
  | exception Fennec_linker.Does_not_fit why -> fail does_not_fit (why ^ "\n")
  (* what the app itself has raised, said as OCaml says it *)
  | exception why -> let trace = Printexc.get_raw_backtrace () in fail 2 ("Fatal error: exception " ^ Printexc.to_string why ^ "\n" ^ Printexc.raw_backtrace_to_string trace)

let set = List.iter (fun (name, value) -> Unix.putenv name value)

let run ~parent_is fork pieces =
  Sys.set_signal Sys.sigchld Signal_default;
  Sys.set_signal Sys.sigpipe Signal_default;
  List.iter Unix.close [ line; ended; ends ];
  speak_to_who_asked fork.number;
  set ((parent, string_of_int parent_is) :: (sockets, held ()) :: fork.settings);
  Sys.chdir fork.folder;
  (match pieces with Ok pieces -> run_the_app pieces | Error why -> fail does_not_fit (why ^ "\n"));
  exit 0

(* ---- in the parent ---- *)

(* a package may have started a domain, and then there are no copies *)
let copy () = try Unix.fork () with Failure why -> say line (Loaded (Some why)); exit 1

let fork (asked : fork) =
  let parent_is = Unix.getpid () in
  let pieces = match List.concat_map Fennec_linker.pieces asked.files with pieces -> Ok pieces | exception Fennec_linker.Does_not_fit why -> Error why in
  match copy () with
  | 0 -> (try run ~parent_is asked pieces with Unix.Unix_error (why, call, about) -> fail does_not_fit (Printf.sprintf "%s %s: %s\n" call about (Unix.error_message why)))
  | pid -> Hashtbl.replace forks pid asked.number; say line (Began { number = asked.number; pid })

let again program env =
  let from, into = Unix.pipe ~cloexec:true () in
  let sockets = !sockets_held in
  (* a pipe takes more than this without somebody who reads *)
  say into { line; sockets; answers = !answers; forks = List.of_seq (Hashtbl.to_seq forks) };
  Unix.close into;
  Unix.dup2 ~cloexec:false from Unix.stdin;
  Unix.close from;
  List.iter Unix.clear_close_on_exec (line :: List.map snd sockets);
  try Unix.execvpe program.(0) program env
  with Unix.Unix_error (why, _, _) -> say line (Loaded (Some (program.(0) ^ ": " ^ Unix.error_message why))); exit 1

(* A copy speaks with him: he may take his time, or have called without wanting anything. *)
let receive text listens =
  match Unix.accept ~cloexec:true listens with
  | exception Unix.Unix_error _ -> ()
  | visitor, _ ->
    if copy () = 0 then begin
      (try
         Unix.setsockopt_float visitor SO_RCVTIMEO 5.;
         let piece = Bytes.create 4096 in
         let is_all said = let n = String.length said in n >= 4 && String.sub said (n - 4) 4 = "\r\n\r\n" in
         let rec hear said = if not (is_all said || String.length said > 65536) then match Unix.read visitor piece 0 4096 with 0 -> () | n -> hear (said ^ Bytes.sub_string piece 0 n) in
         hear "";
         ignore (Unix.write_substring visitor text 0 (String.length text));
         Unix.shutdown visitor SHUTDOWN_SEND
       with Unix.Unix_error _ -> ());
      Unix._exit 0
    end;
    Unix.close visitor

let rec reap () =
  match Unix.waitpid [ WNOHANG ] (-1) with
  | 0, _ | (exception Unix.Unix_error (ECHILD, _, _)) -> ()
  | exception Unix.Unix_error (EINTR, _, _) -> reap ()
  | pid, status ->
    Option.iter (fun number -> Hashtbl.remove forks pid; say line (Ended { number; status })) (Hashtbl.find_opt forks pid);
    reap ()

let end_forks () = Hashtbl.iter (fun pid _ -> try Unix.kill pid Sys.sigterm with Unix.Unix_error _ -> ()) forks

(* what lacks a part is of no use to anybody *)
let load_or_end files = let wrong = load files in say line (Loaded wrong); if wrong <> None then (end_forks (); exit 1)

let answer = function
  | Load files -> load_or_end files
  | Forget files -> List.iter Fennec_linker.forget files
  | Listen places -> listen places
  | Answer text -> answers := text
  | Fork asked -> fork asked
  | Again { program; env } -> again program env

let rec attend () =
  let listening = if !answers = None then [] else List.map snd !sockets_held in
  (match Unix.select (line :: ended :: listening) [] [] (-1.) with
   | exception Unix.Unix_error (EINTR, _, _) -> ()
   | ready, _, _ ->
     if List.mem ended ready then (ignore (Unix.read ended (Bytes.create 64) 0 64); reap ());
     if List.mem line ready then answer (hear line)
     else Option.iter (fun text -> List.iter (fun socket -> if List.mem socket ready then receive text socket) listening) !answers);
  attend ()

let () =
  let nothing = Unix.openfile "/dev/null" [ O_RDONLY; O_CLOEXEC ] 0 in
  Unix.dup2 ~cloexec:false nothing Unix.stdin;
  Unix.close nothing;
  Unix.set_nonblock ends;
  Sys.set_signal Sys.sigpipe Signal_ignore;
  Sys.set_signal Sys.sigchld (Signal_handle (fun _ -> try ignore (Unix.write_substring ends "." 0 1) with Unix.Unix_error _ -> ()));
  (* who has ended while this program started *)
  reap ();
  (* nobody asks any more: all of it ends *)
  try attend () with End_of_file | Unix.Unix_error _ -> end_forks ()
