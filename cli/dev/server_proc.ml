(* See server_proc.mli. Our server child process: its pid, the read-end of its merged stdout+stderr,
   and the partial-line carry buffer — bundled in one value so they move together (the supervisor
   holds at most one, as the [Up] arm of its state, so a live pid can never pair with a dead/absent
   pipe). The line CLASSIFIER is pure and total (unit-tested); the EFFECT of each line stays with
   the supervisor, which passes [drain] an [on_line] callback. *)

module Dev_proto = Paw.Dev_proto

type t = { pid : int; fd : Unix.file_descr; carry : Buffer.t; mutable eof : bool; mutable said : string list (* newest first *) }

type parsed =
  | Urls of (string * string) list (* the server bound and reported its dev URLs, as (name, url) pairs *)
  | Port_busy of int (* the server could not bind: this port is held *)
  | Http of Paw.Access.t (* one finished HTTP request, framed by the app's dev-mode logger *)
  | Chatter (* the server's own framework noise (or a blank line) — ignore *)
  | App_log of string (* the user's application output — relay verbatim *)

(* ORDER MATTERS: an [fennec:http] line must be tried BEFORE the chatter fallthrough. Its prefix
   ([fennec:http]) shares a stem with the chatter prefix ([fennec]) but is NOT a prefix-match of it
   (they diverge at the ':' vs ']'), so without this arm it would fall through to App_log, not Chatter. *)
let classify_line raw =
  let line = String.trim raw in
  match Dev_proto.parse_urls_line line with
  | Some urls -> Urls urls
  | None -> (
    match Dev_proto.parse_port_busy line with
    | Some p -> Port_busy p
    | None -> (
      match Dev_proto.parse_http_line line with
      | Some access -> Http access
      | None -> if line = "" || Dev_proto.starts_with line Dev_proto.chatter_prefix then Chatter else App_log line))

(* ──── tests: classify_line ──── *)

let%test "a urls report -> Urls" =
  classify_line "[fennec:urls] web=http://localhost:8200 admin=http://localhost:8201"
  = Urls [ ("web", "http://localhost:8200"); ("admin", "http://localhost:8201") ]

let%test "a port-busy line -> Port_busy" =
  classify_line "fennec: port 8200 is already in use — another server is holding it."
  = Port_busy 8200

let%test "framework chatter -> Chatter" =
  classify_line "[fennec] serving 2 endpoint(s)" = Chatter

let%test "a blank line -> Chatter" =
  classify_line "" = Chatter

let%test "whitespace-only -> Chatter" =
  classify_line "   " = Chatter

let%test "an app log -> App_log (trimmed)" =
  classify_line "  hello from the app  " = App_log "hello from the app"

let%test "leading/trailing space on a urls line still parses" =
  classify_line "  [fennec:urls] web=http://x  " = Urls [ ("web", "http://x") ]

let%test "a structured http line -> Http (round-trips the access event)" =
  let a : Paw.Access.t =
    { ts = 0.; meth = "GET"; path = "/health"; status = 200; dur_us = 1234; bytes = 17;
      ip = Some "127.0.0.1"; req_id = None; error = None; version = "HTTP/1.1"; host = "localhost" }
  in
  match classify_line (Paw.Dev_proto.http_line a) with
  | Http b -> b.meth = "GET" && b.path = "/health" && b.status = 200 && b.dur_us = 1234 && b.bytes = 17
  | _ -> false

let%test "an http line is NOT mistaken for chatter" =
  let a : Paw.Access.t =
    { ts = 0.; meth = "POST"; path = "/x"; status = 500; dur_us = 9; bytes = 0; ip = None;
      req_id = None; error = Some "boom"; version = "HTTP/1.1"; host = "" }
  in
  match classify_line (Paw.Dev_proto.http_line a) with Http _ -> true | _ -> false

(* A bytecode server is launched as [ocamlrun server.bc], never exec'd as a #! script. Every rebuild
   writes a NEW file, and macOS assesses a freshly written executable the first time it is exec'd —
   measured 0.28 s vs 0.10 s to a bound server, paid on EVERY restart. The interpreter never changes,
   so it was assessed once. A native executable has no interpreter to go through: it is exec'd as is.
   Only the first two bytes are read unless they are "#!", so a native image is never scanned. *)
let command_of exe =
  let direct = (exe, [| exe |]) in
  match
    In_channel.with_open_bin exe (fun ic ->
        if In_channel.really_input_string ic 2 = Some "#!" then In_channel.input_line ic else None)
  with
  | Some line -> (
    match List.filter (( <> ) "") (String.split_on_char ' ' (String.trim line)) with
    | interp :: args when Sys.file_exists interp -> (interp, Array.of_list ((interp :: args) @ [ exe ]))
    | _ -> direct)
  | None -> direct
  | exception Sys_error _ -> direct

let%test "a #! bytecode image runs through its interpreter; anything else is exec'd as is" =
  let script = Filename.temp_file "fennec-srv" ".bc" and plain = Filename.temp_file "fennec-srv" ".exe" in
  Out_channel.with_open_bin script (fun oc -> output_string oc "#!/bin/sh\nexit 0\n");
  Out_channel.with_open_bin plain (fun oc -> output_string oc "\xcf\xfa\xed\xfe not a script");
  let ok =
    command_of script = ("/bin/sh", [| "/bin/sh"; script |])
    && command_of plain = (plain, [| plain |])
    && command_of "/nonexistent/server.bc" = ("/nonexistent/server.bc", [| "/nonexistent/server.bc" |])
  in
  Sys.remove script; Sys.remove plain;
  ok

let start ~exe ~env =
  try
    (* now (post-build) the project's C-stub dll dirs exist — put them on CAML_LD_LIBRARY_PATH so a
       bytecode server can dlopen them (e.g. the mongo driver); inherited by the spawned child *)
    Stublibs.ensure ();
    let rd, wr = Unix.pipe () in
    let merged_env =
      let table = Hashtbl.create 64 in
      let add raw =
        match String.index_opt raw '=' with
        | None -> ()
        | Some i ->
          let key = String.sub raw 0 i in
          let value = String.sub raw (i + 1) (String.length raw - i - 1) in
          Hashtbl.replace table key value
      in
      Array.iter add (Unix.environment ());
      Array.iter
        (fun raw ->
          match String.index_opt raw '=' with
          | None -> ()
          | Some i ->
            let key = String.sub raw 0 i in
            let value = String.sub raw (i + 1) (String.length raw - i - 1) in
            Hashtbl.replace table key value)
        env;
      Hashtbl.fold (fun key value acc -> (key ^ "=" ^ value) :: acc) table [] |> Array.of_list
    in
    let prog, argv = command_of exe in
    let pid = Unix.create_process_env prog argv merged_env Unix.stdin wr wr in
    Unix.close wr;
    Some { pid; fd = rd; carry = Buffer.create 256; eof = false; said = [] }
  with _ -> None

let pid t = t.pid
let output_fd t = if t.eof then None else Some t.fd

let said_kept = 60
let said t = List.rev t.said

let drain t ~on_line =
  let hear raw =
    let line = classify_line raw in
    (match line with App_log l -> t.said <- List.filteri (fun i _ -> i < said_kept) (l :: t.said) | _ -> ());
    on_line line
  in
  let rec go () =
    match (try Unix.select [ t.fd ] [] [] 0.0 with _ -> ([], [], [])) with
    | [], _, _ -> ()
    | _ -> (
      let buf = Bytes.create 4096 in
      match (try Unix.read t.fd buf 0 (Bytes.length buf) with _ -> 0) with
      | 0 -> t.eof <- true (* EOF — the server's gone; the supervisor notices via [reap] *)
      | k ->
        Buffer.add_subbytes t.carry buf 0 k;
        let s = Buffer.contents t.carry in
        Buffer.clear t.carry;
        let n = String.length s and start = ref 0 in
        for i = 0 to n - 1 do
          if s.[i] = '\n' then (hear (String.sub s !start (i - !start)); start := i + 1)
        done;
        if !start < n then Buffer.add_string t.carry (String.sub s !start (n - !start));
        go ())
  in
  go ()

let reap t = match (try Unix.waitpid [ Unix.WNOHANG ] t.pid with _ -> (0, Unix.WEXITED 0)) with 0, _ -> None | _, status -> Some status

let ending = function
  | Unix.WEXITED code -> Printf.sprintf "exited with code %d" code
  | Unix.WSIGNALED signal | Unix.WSTOPPED signal -> "was killed by " ^ Sys.signal_to_string signal

let%test "how a server ended: its code, or the signal's name" =
  ending (Unix.WEXITED 2) = "exited with code 2" && ending (Unix.WSIGNALED Sys.sigsegv) = "was killed by SIGSEGV"

let close t = try Unix.close t.fd with _ -> ()

(* the server drains on SIGTERM (paw's graceful shutdown closes idle connections and websockets at
   once), so it is normally gone within milliseconds: poll finely, and only a server stuck in a
   request past [stop_budget] is SIGKILLed *)
let stop_budget = 0.3
let stop_poll = 0.002

let stop t =
  (try Unix.kill t.pid Sys.sigterm with _ -> ());
  let dead = ref false and i = ref 0 in
  while (not !dead) && float_of_int !i *. stop_poll < stop_budget do
    (match Unix.waitpid [ Unix.WNOHANG ] t.pid with
    | 0, _ -> Unix.sleepf stop_poll (* still alive: wait a beat *)
    | _ -> dead := true
    | exception Unix.Unix_error (Unix.EINTR, _, _) -> () (* a signal interrupted us: just retry *)
    | exception _ -> dead := true (* ECHILD &c: already reaped/gone *));
    incr i
  done;
  if not !dead then (try Unix.kill t.pid Sys.sigkill with _ -> ());
  (try ignore (Unix.waitpid [] t.pid) with _ -> ());
  close t
