(* Supervisor-side client for the resident warm test worker (cli/dev/worker/fennec_test_worker.ml).

   It owns the worker's process and the wire: locate + start the bytecode binary, send a Dynlink chain and
   read the captured result back, end what is not wanted any more. Nothing here waits without looking after
   the dev loop ({!Command.while_waiting}), and nothing raises: a worker that has gone is an [Error], and
   the caller starts another one or goes the cold way.

   Pure protocol (encode/decode of the request + RESULT reply) is split out and unit-tested; the rest is
   IO. The wire format mirrors the worker binary's exactly (see its header). *)

let starts_with ~prefix s =
  String.length s >= String.length prefix && String.sub s 0 (String.length prefix) = prefix

(* ── the framework the worker preloads (mirrors cli/dev/worker/dune) ──────────────────────────────
   These are the PROJECT-LOCAL framework lib names linked into the worker with -linkall. Test_chain
   uses this set to decide warm-vs-cold: a test whose closure needs a project framework lib NOT here
   can't be warm-pathed. Kept in lockstep with cli/dev/worker/dune by hand (the two lists are short and
   change together); the inline tests below assert the core fur SSR floor is present. (opam deps are
   not listed — they ride in transitively; see Test_chain.) *)
let preloaded =
  [ "fennec";
    "fennec-paw";
    "fennec-mongo.bson";
    "fennec-mongo.bson_json";
    "fennec-mongo.driver";
    "fennec-mongo.query";
    "fennec-mongo.minimongo";
    "fennec-mongo.burrow";
    "fennec-mongo.backend";
    "fennec-mongo.dynamic";
    "fennec-mongo.json";
    "fennec-mongo.wire";
    "fennec-mongo.burrow.binary";
    "fennec-mongo.burrow.codec";
    "fennec-mongo.burrow.lmdb";
    "fennec-mongo.burrow.store";
    "fennec-mongo.ffi";
    "fennec.accounts";
    "fennec.accounts.client";
    "fennec.accounts.features";
    "fennec.accounts.primitives";
    "fennec.ddp";
    "fennec.mail";
    "fennec.web";
    "fennec.fur";
    "fennec.fur.form";
    "fennec.fur.handler";
    "fennec.fur.html";
    "fennec.fur.platform";
    "fennec.fur.server";
    "fennec.pulse.live";
    "fennec.pulse.live.client";
    "fennec.pulse.method";
    "fennec.pulse.sift";
    "fennec.pulse.sift.mongo";
    "hunt.unit";
    "hunt.prop" ]

(* ── result of one warm run ──────────────────────────────────────────────────────────────────────
   No pass/fail tally here — that parsing belongs to the caller ({!Dev_tests}), which already does it
   for the cold path; this module is pure transport. *)
type result = {
  exit_code : int;   (* the forked child's exit code: 0 = the test runner succeeded *)
  output : string;   (* the child's combined stdout+stderr (timing sentinel already stripped) *)
  total_ms : float;  (* fork → reap, measured by the worker's parent *)
  dynlink_ms : float;(* time to Dynlink the framework .cma's in the child *)
  run_ms : float;    (* time to load the test .cmo (the test run) in the child *)
}

type failure = Unwanted | Ended

(* ── wire encode/decode (pure — unit-tested) ─────────────────────────────────────────────────────*)

(* what the environment of the run says, a blank line, one object path per line, a blank line *)
let encode_run ~settings chain =
  let block lines = String.concat "" (List.map (fun line -> line ^ "\n") lines) ^ "\n" in
  block (List.map (fun (name, value) -> name ^ "=" ^ value) settings) ^ block chain

(* parse a "RESULT <child_exit> <total_us> <dynlink_us> <run_us> <out_len>" header line *)
let decode_result_header line =
  match String.split_on_char ' ' (String.trim line) with
  | [ "RESULT"; ex; tot; dyn; run; len ] -> (
    match (int_of_string_opt ex, float_of_string_opt tot, float_of_string_opt dyn, float_of_string_opt run, int_of_string_opt len) with
    | Some ex, Some tot, Some dyn, Some run, Some len -> Some (ex, tot, dyn, run, len)
    | _ -> None)
  | _ -> None

(* ── the worker's process ────────────────────────────────────────────────────────────────────────*)

type t = {
  pid : int;
  exe : string;
  linked : float; (* when that was *)
  socket_path : string;
  mutable ended : bool; (* and reaped: its pid may be another's by now *)
  mutable has_answered : bool;
}

let pid t = t.pid
let has_answered t = t.has_answered
let linked exe = try (Unix.stat exe).st_mtime with Unix.Unix_error _ -> 0.
let is_current t = linked t.exe = t.linked

let has_ended t =
  t.ended
  || match Unix.waitpid [ Unix.WNOHANG ] t.pid with
     | 0, _ | (exception Unix.Unix_error (EINTR, _, _)) -> false
     | _ | (exception Unix.Unix_error _) -> t.ended <- true; true

(* ── locating the worker binary ──────────────────────────────────────────────────────────────────
   Resolve the development worker in order:
     1. $FENNEC_TEST_WORKER (explicit override / tests),
     2. <build-context>/cli/dev/worker/fennec_test_worker.bc — the fennec repo dogfood, in the active
        per-profile build dir (so it matches, CRC-wise, the app .cma's the watch builds there),
     3. next to the running fennec exe for installed CLI users.
   None of these existing ⇒ no warm path; the caller stays on the cold path. *)
let candidate_paths ~root =
  let by_env = match Sys.getenv_opt "FENNEC_TEST_WORKER" with Some p when p <> "" -> [ p ] | _ -> [] in
  let in_build = Filename.concat (Build_dir.context_dir ~root) "cli/dev/worker/fennec_test_worker.bc" in
  let near_exe = Filename.concat (Filename.dirname Sys.executable_name) "fennec_test_worker.bc" in
  by_env @ [ in_build; near_exe ]

let find_worker_exe ~root = List.find_opt Sys.file_exists (candidate_paths ~root)

(* [Stublibs.ensure ()] must have run already (the worker dlopens the project's C stubs via
   CAML_LD_LIBRARY_PATH, which spawned children inherit). *)
let spawn ~root () =
  (* writing to the socket of a worker that has just died would end US: an error is what we want *)
  (try Sys.set_signal Sys.sigpipe Sys.Signal_ignore with _ -> ());
  Option.bind (find_worker_exe ~root) @@ fun exe ->
  let socket_path = Fennec_console.Paths.temporary (Printf.sprintf "fennec-tw-%d.sock" (Unix.getpid ())) in
  (* The worker's own stdout/stderr is internal diagnostics ("listening on …", per-run timing) that
     duplicates the [Ui.tested] line — pure noise on the dev terminal, where it leaked raw before.
     FENNEC_DEV_DEBUG=1 shows it when debugging the worker. *)
  let debug = match Sys.getenv_opt "FENNEC_DEV_DEBUG" with Some ("1" | "on" | "true" | "yes") -> true | _ -> false in
  let nothing = Unix.openfile "/dev/null" [ Unix.O_RDWR; Unix.O_CLOEXEC ] 0 in
  let log = if debug then Unix.stderr else nothing in
  let program, argv = Artifact.command_of exe in
  let started = try Some (Unix.create_process program (Array.append argv [| socket_path |]) nothing log log) with Unix.Unix_error _ -> None in
  Unix.close nothing;
  Option.map (fun pid -> { pid; exe; linked = linked exe; socket_path; ended = false; has_answered = false }) started

let shutdown t =
  let tell signal = if not (has_ended t) then try Unix.kill t.pid signal with Unix.Unix_error _ -> () in
  tell Sys.sigterm;
  (* it ends a run that goes on first, and gives that a second *)
  let until = Unix.gettimeofday () +. 2. in
  while (not (has_ended t)) && Unix.gettimeofday () < until do Command.sleep 0.01 done;
  tell Sys.sigkill;
  while not (has_ended t) do Command.sleep 0.01 done;
  try Sys.remove t.socket_path with Sys_error _ -> ()

(* ── run a chain ─────────────────────────────────────────────────────────────────────────────────
   The child's own non-zero exit is an answer like any other, with [exit_code <> 0]. *)

(* one that was just started listens when it is linked, and that takes what the machine needs *)
let rec connect t ~unless =
  let fd = Unix.socket ~cloexec:true Unix.PF_UNIX Unix.SOCK_STREAM 0 in
  match Unix.connect fd (Unix.ADDR_UNIX t.socket_path) with
  | () -> Ok fd
  | exception Unix.Unix_error _ ->
    Unix.close fd;
    if has_ended t then Error Ended else if unless () then Error Unwanted else (Command.sleep 0.02; connect t ~unless)

let write_all fd s =
  let n = String.length s in
  let rec go off = if off < n then go (off + Unix.write_substring fd s off (n - off)) in
  go 0

let answer fd =
  let answered = Unix.in_channel_of_descr fd in
  match decode_result_header (input_line answered) with
  | None -> None
  | Some (exit_code, total_us, dynlink_us, run_us, length) ->
    Some
      { exit_code; output = really_input_string answered length; total_ms = total_us /. 1000.; dynlink_ms = dynlink_us /. 1000.; run_ms = run_us /. 1000. }

let run ?(settings = []) ?(unless = Command.never) t ~chain =
  Result.bind (connect t ~unless) @@ fun fd ->
  Fun.protect ~finally:(fun () -> Unix.close fd) @@ fun () ->
  match write_all fd (encode_run ~settings chain); if Command.readable ~unless fd then Ok (answer fd) else Error Unwanted with
  | Ok (Some result) -> t.has_answered <- true; Ok result
  | Error unwanted -> Error unwanted (* it hears that we hang up *)
  | Ok None | (exception (End_of_file | Sys_error _ | Unix.Unix_error _)) -> shutdown t; Error Ended

(* ═══════════════════════════════════════════════════════════════════════════ *)
(*  Tests — pure wire encode/decode                                          *)
(* ═══════════════════════════════════════════════════════════════════════════ *)

let%test "a request: what the environment says, and what to load, each up to a blank line" =
  encode_run ~settings:[ ("HUNT_LIMIT_S", "10") ] [ "a.cma"; "b.cmo" ] = "HUNT_LIMIT_S=10\n\na.cma\nb.cmo\n\n"
  && encode_run ~settings:[] [ "b.cmo" ] = "\nb.cmo\n\n"

let%test "decode_result_header parses a well-formed header" =
  match decode_result_header "RESULT 0 23000 17000 4000 1899" with
  | Some (0, t, d, r, l) -> t = 23000. && d = 17000. && r = 4000. && l = 1899
  | _ -> false

let%test "decode_result_header reads a non-zero child exit (a real test failure, not a transport miss)" =
  match decode_result_header "RESULT 4 9000 5000 3000 42" with Some (4, _, _, _, 42) -> true | _ -> false

let%test "decode_result_header rejects a malformed header" =
  decode_result_header "RESULT garbage" = None && decode_result_header "PONG" = None

let%test "decode_result_header tolerates a trailing newline" =
  decode_result_header "RESULT 0 1 2 3 4\n" <> None

let%test "candidate_paths includes the in-build worker under the active build context dir" =
  let ps = candidate_paths ~root:"/proj" in
  let expect = Filename.concat (Build_dir.context_dir ~root:"/proj") "cli/dev/worker/" in
  List.exists (starts_with ~prefix:expect) ps

let%test "candidate_paths honours $FENNEC_TEST_WORKER first" =
  let key = "FENNEC_TEST_WORKER" in
  let saved = Sys.getenv_opt key in
  Unix.putenv key "/custom/worker.bc";
  let ps = candidate_paths ~root:"/proj" in
  (match saved with Some v -> Unix.putenv key v | None -> Unix.putenv key "");
  (match ps with first :: _ -> first = "/custom/worker.bc" | [] -> false)

(* the preload set must be a SUPERSET of the example's project-framework closure; the fennec.fur stack
   is the floor any fur SSR test needs *)
let%test "preloaded carries the core fur SSR framework libs" =
  List.for_all (fun l -> List.mem l preloaded)
    [ "fennec.fur"; "fennec.fur.server"; "fennec.pulse.sift"; "fennec.accounts.primitives"; "hunt.unit" ]
