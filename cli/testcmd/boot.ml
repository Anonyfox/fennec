(* Boot one app instance for a suite: spawn the server bytecode with the suite's isolated env,
   wait for its port, and tear it down cleanly. Output goes to a per-instance LOG FILE (not a
   pipe — so a chatty server can never fill a pipe and block, and the log is there for failure
   diagnostics). The bytecode finds its C stubs via the inherited environment (opam's
   CAML_LD_LIBRARY_PATH), and its webroot next to its own exe — so cwd is irrelevant. *)

type t = { pid : int; log_path : string }

let env_array (extra : (string * string) list) =
  let env = Hashtbl.create 64 in
  let add raw =
    match String.index_opt raw '=' with
    | None -> ()
    | Some i ->
      let key = String.sub raw 0 i in
      let value = String.sub raw (i + 1) (String.length raw - i - 1) in
      Hashtbl.replace env key value
  in
  Array.iter add (Unix.environment ());
  List.iter (fun (key, value) -> Hashtbl.replace env key value) extra;
  Hashtbl.fold (fun key value acc -> (key ^ "=" ^ value) :: acc) env [] |> Array.of_list

let spawn ~exe ~(env : (string * string) list) : t =
  (* post-build: put the project's C-stub dll dirs on CAML_LD_LIBRARY_PATH so the bytecode server
     can dlopen them (e.g. the mongo driver) — inherited by the spawned child via [env_array] *)
  Fennec_dev.Stublibs.invalidate (); (* this build may have added a stub library: look again *)
  Fennec_dev.Stublibs.ensure ();
  let log_path = Filename.temp_file "fennec_test_" ".log" in
  let fd = Unix.openfile log_path [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC ] 0o644 in
  (* through its interpreter, like the dev loop: a freshly built image is never exec'd directly *)
  let prog, argv = Fennec_dev.Artifact.command_of exe in
  let pid = Unix.create_process_env prog argv (env_array env) Unix.stdin fd fd in
  Reaper.track pid; (* so Ctrl-C tears this server down even though we're mid-run *)
  Unix.close fd;
  { pid; log_path }

let alive pid = match Unix.waitpid [ Unix.WNOHANG ] pid with 0, _ -> true | _ -> false | exception _ -> false

let port_open port =
  match Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 with
  | fd -> Fun.protect ~finally:(fun () -> try Unix.close fd with _ -> ())
            (fun () -> try Unix.connect fd (Unix.ADDR_INET (Unix.inet_addr_loopback, port)); true with _ -> false)
  | exception _ -> false

let read_log t = try In_channel.with_open_bin t.log_path In_channel.input_all with _ -> ""

(* the app's [fennec:urls] report (name→forced-port url), scanned from the captured log — [Some
   pairs] once the server has printed it, [None] until then (or if it never does — a prod build).
   [Some []] is a genuine "reported nothing", distinct from [None] "not reported yet". *)
let endpoints_of_log t =
  read_log t |> String.split_on_char '\n' |> List.find_map Fennec_host.Dev_proto.parse_urls_line

(* the report is printed in the SAME [on_listen] that opens the port, so it lands in the log at (or
   a hair after) the moment the port answers — poll briefly for it rather than racing the flush.
   [] if the app never reports one (so [~endpoint] is simply unavailable; [~host]/relative still work). *)
let await_endpoints t =
  let rec spin i =
    match endpoints_of_log t with None when i < 20 -> Unix.sleepf 0.05; spin (i + 1) | opt -> Option.value opt ~default:[]
  in
  spin 0

(* block until the instance accepts on [port], or fail (server exited / timed out). On success,
   return the app's endpoint map (name→url) from its [fennec:urls] report, for [~endpoint]. *)
let wait_ready t ~port ~timeout : ((string * string) list, string) result =
  let deadline = Unix.gettimeofday () +. timeout in
  let rec loop () =
    if port_open port then Ok (await_endpoints t)
    else if not (alive t.pid) then Error "the server exited before binding its port"
    else if Unix.gettimeofday () > deadline then Error (Printf.sprintf "the server did not become ready within %.0fs" timeout)
    else (Unix.sleepf 0.05; loop ())
  in
  loop ()

(* SIGTERM, then SIGKILL if it lingers, then reap — guarantees the port is freed. *)
let stop t =
  (try Unix.kill t.pid Sys.sigterm with _ -> ());
  let dead = ref false and i = ref 0 in
  while (not !dead) && !i < 20 do
    (match Unix.waitpid [ Unix.WNOHANG ] t.pid with
     | 0, _ -> Unix.sleepf 0.05
     | _ -> dead := true
     | exception _ -> dead := true);
    incr i
  done;
  if not !dead then ((try Unix.kill t.pid Sys.sigkill with _ -> ()); (try ignore (Unix.waitpid [] t.pid) with _ -> ()));
  Reaper.untrack t.pid (* reaped — drop it from the interrupt registry *)

let cleanup t = try Sys.remove t.log_path with _ -> ()
