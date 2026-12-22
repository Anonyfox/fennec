(* The registry is an IMMUTABLE list behind a ref. Writers (track/untrack) serialize via the
   mutex and swap in a fresh list; [kill_all] reads the ref WITHOUT the lock — an atomic pointer
   read that yields a consistent (if momentarily stale) list. That keeps the signal handler
   deadlock-free: it never has to acquire a lock a worker thread might be holding. *)
let m = Mutex.create ()
let live : int list ref = ref []

let track pid =
  Mutex.lock m;
  Fun.protect ~finally:(fun () -> Mutex.unlock m) (fun () -> live := pid :: !live)

let untrack pid =
  Mutex.lock m;
  Fun.protect ~finally:(fun () -> Mutex.unlock m) (fun () -> live := List.filter (fun p -> p <> pid) !live)

(* wait for a child to end, at most [grace] seconds; reaps it. Another thread may have reaped it first (ECHILD). *)
let ended ~grace pid =
  let deadline = Unix.gettimeofday () +. grace in
  let rec go () =
    match Unix.waitpid [ Unix.WNOHANG ] pid with
    | 0, _ -> Unix.gettimeofday () < deadline && (Unix.sleepf 0.01; go ())
    | _ -> true
    | exception Unix.Unix_error (Unix.EINTR, _, _) -> go ()
    | exception Unix.Unix_error _ -> true
  in
  go ()

(* Asked first, forced only when it lingers: a suite takes down what it started itself (its [fennec dev] and that
   one's server), which it cannot do once it is killed. *)
let kill_all () =
  let pids = !live in
  let signal s pid = try Unix.kill pid s with Unix.Unix_error _ -> () in
  List.iter (signal Sys.sigterm) pids;
  let deadline = Unix.gettimeofday () +. 2. in
  List.iter (fun pid -> if not (ended ~grace:(deadline -. Unix.gettimeofday ()) pid) then signal Sys.sigkill pid) pids

let installed = ref false

let install_signal_handlers () =
  if not !installed then begin
    installed := true;
    let handle s = kill_all (); exit (if s = Sys.sigterm then 143 else 130) in
    (try Sys.set_signal Sys.sigint (Sys.Signal_handle handle) with _ -> ());
    (try Sys.set_signal Sys.sigterm (Sys.Signal_handle handle) with _ -> ())
  end
