(* The parent of all servers and test runs of [fennec dev]. It has loaded the framework and the packages of an app once, and has the app's own modules
   linked. For each server and each run it makes a copy of itself, which takes a millisecond, and that one runs them: no program is linked, and none is started. After a
   change only what has changed is linked again.

   It knows neither Fennec nor hunt nor any app. [fennec] carries this file, and compiles it with the compiler of the project. *)

open Fennec_parent_words

(* what outlives a program that starts [Again]; of a socket that is its number *)
type kept = { line : Unix.file_descr; sockets : ((Unix.sockaddr * bool) * Unix.file_descr) list; answers : string option; forks : (int * int) list; leaving : (Unix.file_descr * int) list }

(* At first the line is the input, and later a pipe with this. An argument would be one of the server's. *)
let kept : kept =
  match (Unix.fstat Unix.stdin).st_kind with
  | S_FIFO -> hear Unix.stdin
  | _ -> { line = Unix.dup Unix.stdin; sockets = []; answers = None; forks = []; leaving = [] }

let line = kept.line
let ended, ends = Unix.pipe ~cloexec:true ()
let forks : (int, int) Hashtbl.t = Hashtbl.of_seq (List.to_seq kept.forks)
let sockets_held = ref kept.sockets
let answers = ref kept.answers
let () = List.iter Unix.set_close_on_exec ((line :: List.map snd kept.sockets) @ List.map fst kept.leaving)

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

let rec wait_at gate = try ignore (Unix.read gate (Bytes.create 1) 0 1); Unix.close gate with Unix.Unix_error (EINTR, _, _) -> wait_at gate

(* A copy has all that its parent has, and what it makes at first is there to stay. The collector would look through all of it for something to take away, which in a large app
   takes a third of the time until the server listens. So for the first second it does not hurry, and what it has left undone it does then. *)
let start_calmly () = ignore (Thread.create (fun () -> Gc.ramp_down (snd (Gc.ramp_up (fun () -> Unix.sleepf 1.)))) ())

let run_the_app gate pieces =
  let all () =
    match (gate, List.rev pieces) with
    | Some gate, last :: before -> Fennec_linker.run (List.rev before); wait_at gate; Fennec_linker.run [ last ]
    | _ -> Fennec_linker.run pieces
  in
  start_calmly ();
  match all () with
  | () -> ()
  (* what the app itself has raised, said as OCaml says it *)
  | exception why -> let trace = Printexc.get_raw_backtrace () in fail 2 ("Fatal error: exception " ^ Printexc.to_string why ^ "\n" ^ Printexc.raw_backtrace_to_string trace)

let set = List.iter (fun (name, value) -> Unix.putenv name value)

(* The last thing that a copy does is to say so. The system then needs ten milliseconds and more to take a large process apart, and nobody has to wait for that. *)
let leaving : (Unix.file_descr * int) list ref = ref kept.leaving

let has_left ear = Unix.close ear; leaving := List.remove_assoc ear !leaving

(* those that wait, for whom, and what they wait at *)
let gates : (int list * Unix.file_descr) list ref = ref []

let run ~parent_is ~gate ~leaves fork pieces =
  at_exit (fun () -> try ignore (Unix.write_substring leaves "." 0 1) with Unix.Unix_error _ -> ());
  Sys.set_signal Sys.sigchld Signal_default;
  Sys.set_signal Sys.sigpipe Signal_default;
  List.iter Unix.close ((line :: ended :: ends :: List.map snd !gates) @ List.map fst !leaving);
  speak_to_who_asked fork.number;
  set ((parent, string_of_int parent_is) :: (sockets, held ()) :: fork.settings);
  Sys.chdir fork.folder;
  (match pieces with Ok pieces -> run_the_app gate pieces | Error why -> fail does_not_fit (why ^ "\n"));
  exit 0

(* ---- in the parent ---- *)

(* a package may have started a domain, and then there are no copies *)
let copy () = try Unix.fork () with Failure why -> say line (Loaded (Some why)); exit 1

(* a word and not just its end, for other copies may have it open too *)
let open_gates which =
  let now, later = List.partition (fun (after, _) -> which after) !gates in
  gates := later;
  List.iter (fun (_, gate) -> (try ignore (Unix.write_substring gate "." 0 1) with Unix.Unix_error _ -> ()); Unix.close gate) now

let is_running number = List.exists (fun (_, other) -> other = number) !leaving && Hashtbl.fold (fun _ other found -> found || other = number) forks false
let gate after = if List.exists is_running after then (let gate, opens = Unix.pipe ~cloexec:true () in gates := (after, opens) :: !gates; Some gate) else None

let lists : (int * Fennec_linker.file list) list ref = ref []
let list number files = lists := (number, List.map Fennec_linker.file files) :: List.filteri (fun i _ -> i < most_lists - 1) !lists

let fork (asked : fork) =
  let parent_is = Unix.getpid () in
  let fitting () = let pieces = List.concat_map Fennec_linker.pieces (List.assoc asked.list !lists) in Fennec_linker.check pieces; pieces in
  let pieces = match fitting () with pieces -> Ok pieces | exception Fennec_linker.Does_not_fit why -> Error why in
  let gate = gate asked.after and left, leaves = Unix.pipe ~cloexec:true () in
  match copy () with
  | 0 -> (try run ~parent_is ~gate ~leaves asked pieces with Unix.Unix_error (why, call, about) -> fail does_not_fit (Printf.sprintf "%s %s: %s\n" call about (Unix.error_message why)))
  | pid -> Option.iter Unix.close gate; Unix.close leaves; leaving := (left, asked.number) :: !leaving; Hashtbl.replace forks pid asked.number; say line (Began { number = asked.number; pid })

let again program env =
  open_gates (Fun.const true);
  let from, into = Unix.pipe ~cloexec:true () in
  let sockets = !sockets_held in
  (* a pipe takes more than this without somebody who reads *)
  say into { line; sockets; answers = !answers; forks = List.of_seq (Hashtbl.to_seq forks); leaving = !leaving };
  Unix.close into;
  Unix.dup2 ~cloexec:false from Unix.stdin;
  Unix.close from;
  List.iter Unix.clear_close_on_exec ((line :: List.map snd sockets) @ List.map fst !leaving);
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

let pass () = open_gates (fun after -> not (List.exists is_running after))

let rec reap () =
  match Unix.waitpid [ WNOHANG ] (-1) with
  | 0, _ | (exception Unix.Unix_error (ECHILD, _, _)) -> ()
  | exception Unix.Unix_error (EINTR, _, _) -> reap ()
  | pid, status ->
    Option.iter (fun number -> Hashtbl.remove forks pid; say line (Ended { number; status })) (Hashtbl.find_opt forks pid);
    pass ();
    reap ()

let end_forks () = Hashtbl.iter (fun pid _ -> try Unix.kill pid Sys.sigterm with Unix.Unix_error _ -> ()) forks

(* what lacks a part is of no use to anybody *)
let load_or_end files = let wrong = load files in say line (Loaded wrong); if wrong <> None then (end_forks (); exit 1)

let answer = function
  | Load files -> load_or_end files
  | Forget files -> List.iter Fennec_linker.forget files
  | Listen places -> listen places
  | Answer text -> answers := text
  | Files { list = number; files } -> list number files
  | Fork asked -> fork asked
  | Again { program; env } -> again program env

let rec attend () =
  let listening = if !answers = None then [] else List.map snd !sockets_held in
  (match Unix.select ((line :: ended :: listening) @ List.map fst !leaving) [] [] (-1.) with
   | exception Unix.Unix_error (EINTR, _, _) -> ()
   | ready, _, _ ->
     (match List.filter (fun ear -> List.mem_assoc ear !leaving) ready with [] -> () | left -> List.iter has_left left; pass ());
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
