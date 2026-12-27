(* The parent of all servers and test runs of [fennec dev]. It has loaded the framework and the packages of an app once. For each server and each run it
   makes a copy of itself, which takes a millisecond, and that one loads the app's own modules: no program is linked, and none is started. OCaml takes
   a module in only once, so nothing of the app is ever loaded here. A copy can also become a parent itself, that has those modules of the app which
   nobody works on.

   It knows neither Fennec nor hunt nor any app. [fennec] carries this file, and compiles it with the compiler of the project. *)

open Fennec_parent_words

(* a fork has nothing to read *)
let line = ref (Unix.dup ~cloexec:true Unix.stdin)
let ended, ends = Unix.pipe ~cloexec:true ()
(* what the modules here have written when they were loaded. Whoever has them from here says it as well *)
let said_already = ref ""
let forks : (int, int) Hashtbl.t = Hashtbl.create 4
let sockets_held : ((Unix.sockaddr * bool) * Unix.file_descr) list ref = ref []

let answers : string option ref = ref None

(* the parts of OCaml itself that this program is linked with *)
let is_here file = List.mem (Filename.basename file) [ "stdlib.cma"; "unix.cma"; "threads.cma"; "dynlink.cma" ]

let load files =
  match List.iter Dynlink.loadfile (List.filter (fun file -> not (is_here file)) files) with
  | () -> Gc.compact (); None
  | exception Dynlink.Error why -> Some (Dynlink.error_message why)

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
  Unix.close line;
  print_string !said_already;
  flush stdout

let fail code why = prerr_string why; exit code

let load_the_app file =
  try Dynlink.loadfile file with
  (* what the app itself has raised, said as OCaml says it *)
  | Dynlink.Error (Library's_module_initializers_failed why) -> let trace = Printexc.get_raw_backtrace () in fail 2 ("Fatal error: exception " ^ Printexc.to_string why ^ "\n" ^ Printexc.raw_backtrace_to_string trace)
  | Dynlink.Error why -> fail does_not_fit (Printf.sprintf "%s: %s\n" file (Dynlink.error_message why))

let set = List.iter (fun (name, value) -> Unix.putenv name value)

let run ~parent_is fork =
  Sys.set_signal Sys.sigchld Signal_default;
  Sys.set_signal Sys.sigpipe Signal_default;
  List.iter Unix.close [ !line; ended; ends ];
  speak_to_who_asked fork.number;
  set ((parent, string_of_int parent_is) :: (sockets, held ()) :: fork.settings);
  Sys.chdir fork.folder;
  List.iter load_the_app fork.files;
  exit 0

let become_a_parent ~at ~folder ~settings files =
  Unix.close !line;
  Hashtbl.reset forks;
  (* it hears of its own children, and the other one of its *)
  let own_ended, own_ends = Unix.pipe ~cloexec:true () in
  Unix.dup2 ~cloexec:true own_ended ended;
  Unix.dup2 ~cloexec:true own_ends ends;
  Unix.set_nonblock ends;
  List.iter Unix.close [ own_ended; own_ends ];
  line := call at;
  set ((address, at) :: settings);
  Sys.chdir folder;
  let written = Filename.temp_file "fennec" ".said" in
  let paper = Unix.openfile written [ O_RDWR; O_TRUNC; O_CLOEXEC ] 0o600 in
  Unix.unlink written;
  List.iter (Unix.dup2 ~cloexec:false paper) [ Unix.stdout; Unix.stderr ];
  let wrong = match List.iter Dynlink.loadfile files with () -> None | exception Dynlink.Error why -> Some (Dynlink.error_message why) in
  flush_all ();
  ignore (Unix.lseek paper 0 SEEK_SET);
  said_already := In_channel.input_all (Unix.in_channel_of_descr paper);
  say !line (Loaded wrong);
  if wrong <> None then Unix._exit 1

(* ---- in the parent ---- *)

(* a module of the app may have started a domain, and then there are no copies *)
let copy () = try Unix.fork () with Failure why -> say !line (Loaded (Some why)); exit 1

let fork (asked : fork) =
  let parent_is = Unix.getpid () in
  match copy () with
  | 0 -> (try run ~parent_is asked with Unix.Unix_error (why, call, about) -> fail does_not_fit (Printf.sprintf "%s %s: %s\n" call about (Unix.error_message why)))
  | pid -> Hashtbl.replace forks pid asked.number; say !line (Began { number = asked.number; pid })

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
    Option.iter (fun number -> Hashtbl.remove forks pid; say !line (Ended { number; status })) (Hashtbl.find_opt forks pid);
    reap ()

(* what lacks a part is of no use to anybody *)
let load_or_end files = let wrong = load files in say !line (Loaded wrong); if wrong <> None then exit 1

let answer = function Load files -> load_or_end files | Listen places -> listen places | Answer text -> answers := text | Fork asked -> fork asked
  | Further { address; folder; settings; files } -> if copy () = 0 then become_a_parent ~at:address ~folder ~settings files

let rec attend () =
  let listening = if !answers = None then [] else List.map snd !sockets_held in
  (match Unix.select (!line :: ended :: listening) [] [] (-1.) with
   | exception Unix.Unix_error (EINTR, _, _) -> ()
   | ready, _, _ ->
     if List.mem ended ready then (ignore (Unix.read ended (Bytes.create 64) 0 64); reap ());
     if List.mem !line ready then answer (hear !line)
     else Option.iter (fun text -> List.iter (fun socket -> if List.mem socket ready then receive text socket) listening) !answers);
  attend ()

let () =
  Dynlink.allow_unsafe_modules true;
  let nothing = Unix.openfile "/dev/null" [ O_RDONLY; O_CLOEXEC ] 0 in
  Unix.dup2 ~cloexec:false nothing Unix.stdin;
  Unix.close nothing;
  Unix.set_nonblock ends;
  Sys.set_signal Sys.sigpipe Signal_ignore;
  Sys.set_signal Sys.sigchld (Signal_handle (fun _ -> try ignore (Unix.write_substring ends "." 0 1) with Unix.Unix_error _ -> ()));
  (* nobody asks any more: all of it ends *)
  try attend () with End_of_file | Unix.Unix_error _ -> Hashtbl.iter (fun pid _ -> try Unix.kill pid Sys.sigterm with Unix.Unix_error _ -> ()) forks
