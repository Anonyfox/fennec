(* See lifeline.mli. Between the two stands a process of ours that waits for the program and reads a pipe which only the caller
   holds open: the pipe closes when the caller ends, however it ends. *)

type t = { pid : int; line : Unix.file_descr }

let command = "__lifeline"
let patience = 5.

let start ~mark ~stdout ~stderr argv =
  let theirs, line = Unix.pipe ~cloexec:true () in
  let self = Sys.executable_name in
  let pid = Unix.create_process self (Array.of_list (self :: command :: mark :: argv)) theirs stdout stderr in
  Unix.close theirs;
  { pid; line }

let pid t = t.pid
let close t = try Unix.close t.line with Unix.Unix_error _ -> ()

let rec make_folder dir = if not (Sys.file_exists dir) then (make_folder (Filename.dirname dir); Sys.mkdir dir 0o777)

let hold ~mark argv =
  (try ignore (Unix.setsid ()) with Unix.Unix_error _ -> ());
  make_folder (Filename.dirname mark) (* the first build of a project: there is none yet *);
  Out_channel.with_open_bin mark ignore;
  let nothing = Unix.openfile "/dev/null" [ Unix.O_RDONLY ] 0 in
  let program = Unix.create_process (List.hd argv) (Array.of_list argv) nothing Unix.stdout Unix.stderr in
  let send signal = try Unix.kill program signal with Unix.Unix_error _ -> () in
  let asked = ref None in
  let ask_to_end () = if !asked = None then (asked := Some (Unix.gettimeofday ()); send Sys.sigterm) in
  List.iter (fun s -> Sys.set_signal s (Sys.Signal_handle (fun _ -> ask_to_end ()))) [ Sys.sigterm; Sys.sigint; Sys.sighup ];
  Sys.set_signal Sys.sigchld (Sys.Signal_handle ignore) (* interrupts the wait *);
  let rec wait line =
    match Unix.waitpid [ Unix.WNOHANG ] program with
    | exception Unix.Unix_error (Unix.EINTR, _, _) -> wait line
    | 0, _ -> (
      (match !asked with Some since when Unix.gettimeofday () -. since > patience -> send Sys.sigkill | _ -> ());
      match Unix.select line [] [] (if !asked = None then 1. else 0.05) with
      | [], _, _ | (exception Unix.Unix_error (Unix.EINTR, _, _)) -> wait line
      | _ -> ask_to_end (); wait [] (* nobody writes: there is something to read when the caller is gone *))
    | _, Unix.WEXITED code -> (try Sys.remove mark with Sys_error _ -> ()); code
    | _, (Unix.WSIGNALED _ | Unix.WSTOPPED _) -> 1
  in
  wait [ Unix.stdin ]
