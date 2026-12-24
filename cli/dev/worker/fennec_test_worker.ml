(* The resident WARM TEST WORKER — the dev loop's per-edit test runner.

   It pays the macOS "first-exec of a new Mach-O" tax (dyld + code-sign validation, ~320-450ms) ONCE,
   at dev boot, by linking the stable web-test framework into THIS bytecode binary with -linkall.
   Thereafter each edit costs a fork + a handful of Dynlink.loadfile calls + the test run — measured at
   ~8-9ms, ~40-50x faster than relinking and cold-launching a native test exe every save.

   Why fork per run: OCaml refuses to load a module name twice in one process, so a changed module
   could never be re-Dynlinked into a long-lived worker. Forking gives each run a fresh address space,
   so v1 then v2 of the same module load with no conflict. The framework is already in the (copied,
   COW) image, so the child resolves the app's .cma/.cmo against it for free.

   One connection is one run (Stdlib-only — mirrored by the supervisor-side Test_worker client):
     asked:    <NAME=VALUE>\n … \n (blank)   what the environment of the run says
               <path>\n … \n (blank)         the objects to load
     answered: RESULT <child_exit> <total_us> <dynlink_us> <run_us> <out_len>\n
               then <out_len> bytes of the child's combined stdout+stderr.
   Who hangs up before the answer does not want it any more: the child is ended, whatever it does.
   The objects are the list from Test_chain.objects: the app .cma's (dependency order) then the
   test .cmo. The LAST object is the test module — loading it runs the inline-test runner — so the
   child times "load all but the last" (pure framework-cma Dynlink) vs "load the last" (the test run)
   to give an honest dynlink-vs-run split; the parent times the whole fork→reap for [total_us]. *)

let () = Dynlink.allow_unsafe_modules true (* the framework .cma's were built without -unsafe guards *)

(* Sentinel child-exit for "the chain could not be LOADED" (a Dynlink CRC/interface mismatch — e.g.
   the worker's preloaded framework was built in a different profile than the app .cma's, or a new
   opam dep the worker lacks). The supervisor maps this exact code to a COLD fallback rather than a
   test failure, so a load problem never shows up as a false red test. A real test that happens to
   exit 75 simply also falls back to cold (which re-runs it correctly) — safe either way. *)
let load_failed_exit = 75

(* Never outlive the dev supervisor (our direct parent): if `fennec dev` dies — even by SIGKILL, which
   it can't clean up after, and with no next run to reap us — we'd otherwise linger forever holding the
   socket. We capture the parent pid at startup and exit the moment getppid() stops matching it (a
   reparent to init/launchd/a subreaper). Mirrors the server's parent-watch (fennec/app/fennec.ml);
   immune to pid recycling (getppid is our real current parent). Looked at four times a second,
   while a run goes on too. *)
let parent = Unix.getppid ()
let parent_gone () = Unix.getppid () <> parent

let server = Unix.socket ~cloexec:true Unix.PF_UNIX Unix.SOCK_STREAM 0

(* what there is to read from, after [wait] seconds at most *)
let readable fds wait = match Unix.select fds [] [] wait with ready, _, _ -> ready | exception Unix.Unix_error (Unix.EINTR, _, _) -> []

let now_us () = Unix.gettimeofday () *. 1_000_000.0

(* the child writes its dynlink/run split on this sentinel line so the parent can strip it back out of
   the captured output. \x00 can't appear in test text, so the split is unambiguous. *)
let timing_prefix = "\x00FENNEC_TW_TIMING "

(* ── timing sentinel: split the child's [dynlink_us]/[run_us] back out of its captured output ───── *)

let starts_with ~prefix s =
  String.length s >= String.length prefix && String.sub s 0 (String.length prefix) = prefix

(* parse "key=NNN" out of a space-separated sentinel line *)
let parse_kv line key =
  String.split_on_char ' ' line
  |> List.find_map (fun t ->
         match String.index_opt t '=' with
         | Some i when String.sub t 0 i = key -> float_of_string_opt (String.sub t (i + 1) (String.length t - i - 1))
         | _ -> None)
  |> Option.value ~default:0.0

(* find the sentinel (the unique line starting with [timing_prefix]) anywhere in [raw], parse its two
   values, and return [raw] with exactly that line removed. Robust to trailing newlines / empty lines
   that [String.split_on_char] leaves behind. *)
let strip_timing raw =
  let lines = String.split_on_char '\n' raw in
  let sentinel = List.find_opt (starts_with ~prefix:timing_prefix) lines in
  match sentinel with
  | None -> (0.0, 0.0, raw)
  | Some s ->
    let kept = List.filter (fun l -> not (starts_with ~prefix:timing_prefix l)) lines in
    (* drop a single trailing empty element (the newline after the last real line) so we don't append
       a spurious blank line to the test output *)
    let kept = match List.rev kept with "" :: rest -> List.rev rest | _ -> kept in
    (parse_kv s "dynlink_us", parse_kv s "run_us", String.concat "\n" kept)

(* ── the child: load the chain, which runs its tests, and tell how long both took ────────────────── *)

let load_and_run chain =
  let load_one p = Dynlink.loadfile p in
  (* an archive this image already links (the parent derives "what the worker carries" from the
     app's graph; an image can carry more) is satisfied, not an error *)
  let load_archive p = try load_one p with Dynlink.Error (Dynlink.Module_already_loaded _) -> () in
  (* split: all-but-last = the archives to dynlink; last = the test module load (runs the tests) *)
  let rec split acc = function [ x ] -> (List.rev acc, Some x) | x :: xs -> split (x :: acc) xs | [] -> (List.rev acc, None) in
  let cmas, test = split [] chain in
  let code = ref 0 in
  let td0 = now_us () in
  (try List.iter load_archive cmas
   with
   (* a chain that won't LOAD ⇒ load-failed sentinel ⇒ the supervisor retries cold (not a red test) *)
   | Dynlink.Error e -> Printf.eprintf "dynlink error (chain): %s\n%!" (Dynlink.error_message e); code := load_failed_exit
   | e -> Printf.eprintf "exception loading the chain: %s\n%!" (Printexc.to_string e); code := load_failed_exit);
  let td1 = now_us () in
  (* Dune's inline runner calls exit from its initializer. Record the split
     for both that path and runners which return normally. *)
  at_exit (fun () ->
    Printf.printf "%sdynlink_us=%.0f run_us=%.0f\n%!" timing_prefix
      (td1 -. td0) (now_us () -. td1));
  if !code = 0 then Option.iter (fun p ->
    try load_one p with
    | Dynlink.Error e ->
        Printf.eprintf "dynlink error (test): %s\n%!" (Dynlink.error_message e);
        code := load_failed_exit
    | e ->
        Printf.eprintf "exception running test: %s\n%!" (Printexc.to_string e);
        code := 4) test;
  exit !code

(* ── one run in a fresh fork, heard until it ends or nobody wants it any more ────────────────────── *)

(* the child of the run that goes on: nothing of it is to stay behind *)
let child = ref None

(* asked to end, and killed when it has not a second later *)
let stop pid =
  let tell signal = try Unix.kill pid signal with Unix.Unix_error _ -> () in
  tell Sys.sigterm;
  let rec wait looks =
    if looks = 0 then (tell Sys.sigkill; ignore (Unix.waitpid [] pid))
    else match Unix.waitpid [ Unix.WNOHANG ] pid with 0, _ -> Unix.sleepf 0.01; wait (looks - 1) | _ -> ()
  in
  (try wait 100 with Unix.Unix_error _ -> ());
  child := None

type run = { child_exit : int; total_us : float; dynlink_us : float; run_us : float; output : string }

let run ~asked ~settings chain =
  let said, says = Unix.pipe ~cloexec:true () in
  let began = now_us () in
  (* a SIGTERM in between would not know of the child *)
  ignore (Unix.sigprocmask Unix.SIG_BLOCK [ Sys.sigterm ]);
  let pid = Unix.fork () in
  if pid = 0 then begin
    Sys.set_signal Sys.sigterm Sys.Signal_default;
    ignore (Unix.sigprocmask Unix.SIG_UNBLOCK [ Sys.sigterm ]);
    List.iter (Unix.dup2 says) [ Unix.stdout; Unix.stderr ];
    List.iter Unix.close [ said; says; asked; server ];
    List.iter (fun (name, value) -> Unix.putenv name value) settings;
    load_and_run chain
  end;
  child := Some pid;
  ignore (Unix.sigprocmask Unix.SIG_UNBLOCK [ Sys.sigterm ]);
  Unix.close says;
  let output = Buffer.create 4096 and chunk = Bytes.create 65536 in
  let hear () =
    match Unix.read said chunk 0 (Bytes.length chunk) with
    | 0 -> false
    | n -> Buffer.add_subbytes output chunk 0 n; true
    | exception Unix.Unix_error (Unix.EINTR, _, _) -> true
  in
  let rec until_it_ends ~is_open =
    match Unix.waitpid [ Unix.WNOHANG ] pid with
    | 0, _ ->
      (* whoever asked says nothing more: there is something to read when they have hung up. A child that has closed its end is about
         to go, or goes on without a word *)
      let ready = readable (asked :: (if is_open then [ said ] else [])) (if is_open then 0.25 else 0.002) in
      if List.mem asked ready || parent_gone () then (stop pid; None) else until_it_ends ~is_open:(if List.mem said ready then hear () else is_open)
    | _, status ->
      child := None;
      (* what it has started itself may hold the pipe open: only what is there by now *)
      let rec rest () = if readable [ said ] 0. <> [] && hear () then rest () in
      if is_open then rest ();
      Some (match status with Unix.WEXITED n -> n | Unix.WSIGNALED n | Unix.WSTOPPED n -> 128 + n)
  in
  let ended = until_it_ends ~is_open:true in
  Unix.close said;
  let total_us = now_us () -. began in
  let dynlink_us, run_us, output = strip_timing (Buffer.contents output) in
  Option.map (fun child_exit -> { child_exit; total_us; dynlink_us; run_us; output }) ended

(* ── one connection ─────────────────────────────────────────────────────────────────────────────── *)

let write_all fd s =
  let n = String.length s in
  let rec go off = if off < n then go (off + Unix.write_substring fd s off (n - off)) in
  go 0

(* the lines up to an empty one *)
let rec block lines = match input_line lines with "" -> [] | line -> line :: block lines

let setting line = match String.index_opt line '=' with Some i -> (String.sub line 0 i, String.sub line (i + 1) (String.length line - i - 1)) | None -> (line, "")

let serve asked =
  let lines = Unix.in_channel_of_descr asked in
  let settings = List.map setting (block lines) in
  let chain = block lines in
  match run ~asked ~settings chain with
  | None -> Printf.eprintf "[fennec-test-worker] a run was not wanted any more\n%!"
  | Some r ->
    (* the worker's own structured log line (stderr → the dev log) *)
    Printf.eprintf "[fennec-test-worker] run: exit=%d total=%.1fms dynlink=%.1fms run=%.1fms objs=%d\n%!"
      r.child_exit (r.total_us /. 1000.) (r.dynlink_us /. 1000.) (r.run_us /. 1000.) (List.length chain);
    write_all asked
      (Printf.sprintf "RESULT %d %.0f %.0f %.0f %d\n%s" r.child_exit r.total_us r.dynlink_us r.run_us (String.length r.output) r.output)

let () =
  let socket_path =
    match Sys.argv with
    | [| _; p |] -> p
    | _ -> prerr_endline "usage: fennec_test_worker <unix-socket-path>"; exit 64
  in
  (* the socket path is this program's argument, not one for the runners it loads *)
  Hunt_unit.Cli.instead := Some [];
  Sys.set_signal Sys.sigterm (Sys.Signal_handle (fun _ -> Option.iter stop !child; exit 0));
  (* don't die when a client disconnects mid-write *)
  (try Sys.set_signal Sys.sigpipe Sys.Signal_ignore with _ -> ());
  (try Unix.unlink socket_path with _ -> ());
  Unix.bind server (Unix.ADDR_UNIX socket_path);
  Unix.listen server 8;
  Printf.eprintf "[fennec-test-worker] listening on %s\n%!" socket_path;
  while not (parent_gone ()) do
    if readable [ server ] 0.25 <> [] then
      match Unix.accept ~cloexec:true server with
      | asked, _ -> Fun.protect ~finally:(fun () -> Unix.close asked) (fun () -> try serve asked with End_of_file | Sys_error _ | Unix.Unix_error _ -> ())
      | exception Unix.Unix_error _ -> ()
  done
