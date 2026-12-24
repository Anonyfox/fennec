(* See console_app.mli. *)

module D = Paw.Dev_proto

type t = { pid : int; socket : string; log : string }

let patience = 60.

let answers socket =
  let fd = Unix.socket Unix.PF_UNIX Unix.SOCK_STREAM 0 in
  Fun.protect
    ~finally:(fun () -> Unix.close fd)
    (fun () -> match Unix.connect fd (Unix.ADDR_UNIX socket) with () -> true | exception Unix.Unix_error _ -> false)

let remove file = try Sys.remove file with Sys_error _ -> ()

let stop t =
  (try Unix.kill t.pid Sys.sigterm with Unix.Unix_error _ -> ());
  List.iter remove [ t.socket; t.log ]

let wait t = try ignore (Unix.waitpid [] t.pid) with Unix.Unix_error _ -> ()

let start ~program ~socket =
  remove socket;
  let log = Filename.temp_file "fennec-console-" ".log" in
  let out = Unix.openfile log [ Unix.O_WRONLY ] 0 and nothing = Unix.openfile "/dev/null" [ Unix.O_RDONLY ] 0 in
  let env =
    Command.environment
      [ (D.env_console_sock, socket);
        (D.env_dev_parent, string_of_int (Unix.getpid ())) (* it ends when we are gone *);
        (D.env_mode, "development") ]
  in
  let interpreter, argv = Artifact.command_of program in
  let pid = Unix.create_process_env interpreter argv env nothing out out in
  List.iter Unix.close [ out; nothing ];
  let t = { pid; socket; log } in
  Ending.add (fun () -> stop t);
  let until = Unix.gettimeofday () +. patience in
  let rec up () =
    answers socket
    || Unix.gettimeofday () < until
       && (match Unix.waitpid [ Unix.WNOHANG ] pid with 0, _ -> Command.sleep 0.01; up () | _ | (exception Unix.Unix_error _) -> false)
  in
  if up () then Ok t
  else begin
    let said = In_channel.with_open_bin log In_channel.input_all in
    stop t;
    Error (String.trim said)
  end

let%test "bytecode need be no program of its own: it is started through its interpreter [budget 500ms: starts a shell]" =
  let program = Filename.temp_file "fennec-console" ".bc" in
  Out_channel.with_open_bin program (fun file -> Out_channel.output_string file "#!/bin/sh\necho the app says why\n");
  let ended = start ~program ~socket:(program ^ ".sock") in
  Sys.remove program;
  ended = Error "the app says why"
