(* See command.mli. *)

type ended = { status : Unix.process_status; out : string; err : string }

let succeeded e = e.status = Unix.WEXITED 0

(* our end of a pipe, and what came through it; the end is closed once the program has closed its own *)
type pipe = { fd : Unix.file_descr; said : Buffer.t; mutable is_open : bool }
type running = { pid : int; out : pipe; err : pipe }
type t = { env : string array; mutable now : running option; mutable next : string list list; mutable past : ended list }

let jobs : t list ref = ref []
let idle = ref ignore
let while_waiting f = idle := f

let environment added =
  let replaced entry = List.exists (fun (name, _) -> String.starts_with ~prefix:(name ^ "=") entry) added in
  let own = List.filter (fun entry -> not (replaced entry)) (Array.to_list (Unix.environment ())) in
  Array.of_list (List.map (fun (name, value) -> name ^ "=" ^ value) added @ own)

let spawn env argv =
  let out, their_out = Unix.pipe ~cloexec:true () and err, their_err = Unix.pipe ~cloexec:true () in
  let nothing = Unix.openfile "/dev/null" [ O_RDONLY; O_CLOEXEC ] 0 in
  Fun.protect
    ~finally:(fun () -> List.iter Unix.close [ nothing; their_out; their_err ])
    (fun () ->
      match Unix.create_process_env (List.hd argv) (Array.of_list argv) env nothing their_out their_err with
      | pid -> { pid; out = { fd = out; said = Buffer.create 4096; is_open = true }; err = { fd = err; said = Buffer.create 256; is_open = true } }
      | exception e -> Unix.close out; Unix.close err; raise e)

let rec next t =
  match t.next with
  | [] -> t.now <- None; jobs := List.filter (fun job -> job != t) !jobs
  | argv :: rest -> (
    t.next <- rest;
    match spawn t.env argv with
    | running -> t.now <- Some running
    | exception Unix.Unix_error (why, _, _) ->
      t.past <- { status = WEXITED 127; out = ""; err = List.hd argv ^ ": " ^ Unix.error_message why } :: t.past;
      next t)

let close pipe = if pipe.is_open then (pipe.is_open <- false; Unix.close pipe.fd)

let read pipe =
  let chunk = Bytes.create 65536 in
  match Unix.read pipe.fd chunk 0 (Bytes.length chunk) with
  | 0 -> close pipe
  | n -> Buffer.add_subbytes pipe.said chunk 0 n
  | exception Unix.Unix_error (EINTR, _, _) -> ()

(* what has come through by now *)
let rec drain pipe =
  if pipe.is_open then
    match Unix.select [ pipe.fd ] [] [] 0. with
    | [], _, _ -> ()
    | _ -> read pipe; drain pipe
    | exception Unix.Unix_error (EINTR, _, _) -> drain pipe

let ended t r status =
  List.iter (fun pipe -> drain pipe; close pipe) [ r.out; r.err ];
  t.past <- { status; out = Buffer.contents r.out.said; err = Buffer.contents r.err.said } :: t.past;
  next t

let pipes r = List.filter (fun pipe -> pipe.is_open) [ r.out; r.err ]

(* one turn for all that runs: draw, wait for a word or [seconds], hear it, go on with the next program. Whether there is something to
   read from [also] is all that is said of that *)
let turn ?also seconds =
  !idle ();
  let running = List.filter_map (fun t -> Option.map (fun r -> (t, r)) t.now) !jobs in
  let ends = List.concat_map (fun (_, r) -> pipes r) running in
  let all = Option.to_list also @ List.map (fun p -> p.fd) ends in
  let ready = match Unix.select all [] [] seconds with fds, _, _ -> fds | exception Unix.Unix_error (EINTR, _, _) -> [] in
  List.iter (fun pipe -> if List.mem pipe.fd ready then read pipe) ends;
  List.iter
    (fun (t, r) ->
      (* a program that has closed both is ending; one that ended may have left a child behind which holds them open *)
      let flags = if pipes r = [] then [] else [ Unix.WNOHANG ] in
      if pipes r = [] || ready = [] then
        match Unix.waitpid flags r.pid with
        | 0, _ | (exception Unix.Unix_error (EINTR, _, _)) -> ()
        | _, status -> ended t r status)
    running;
  match also with Some fd -> List.mem fd ready | None -> false

let start ?(env = []) programs =
  let t = { env = environment env; now = None; next = programs; past = [] } in
  jobs := t :: !jobs;
  next t;
  t

let rec wait t = if t.now = None then List.rev t.past else (ignore (turn 0.1); wait t)

let sleep seconds =
  let until = Unix.gettimeofday () +. seconds in
  let rec go () =
    let left = until -. Unix.gettimeofday () in
    if left > 0. then (ignore (turn (Float.min left 0.1)); go ())
  in
  go ()

(* asked to, and killed when they have not after so many seconds *)
let finish ~within ts =
  let tell signal = List.iter (fun t -> Option.iter (fun r -> try Unix.kill r.pid signal with Unix.Unix_error _ -> ()) t.now) ts in
  List.iter (fun t -> t.next <- []) ts;
  tell Sys.sigterm;
  let until = Unix.gettimeofday () +. within in
  while List.exists (fun t -> t.now <> None) ts && Unix.gettimeofday () < until do ignore (turn 0.02) done;
  tell Sys.sigkill;
  List.iter (fun t -> ignore (wait t)) ts

let never () = false

let run ?env ?(unless = never) argv =
  let t = start ?env [ argv ] in
  while t.now <> None do
    ignore (turn 0.1);
    if t.now <> None && unless () then finish ~within:1. [ t ]
  done;
  List.hd t.past

let rec readable ?(unless = never) fd = turn ~also:fd 0.1 || ((not (unless ())) && readable ~unless fd)

let stop_all () =
  idle := ignore;
  finish ~within:2. !jobs

(* ──── tests ──── *)

let shell line = [ "/bin/sh"; "-c"; line ]

let%test "what it wrote and how it ended" =
  run (shell "echo out; echo err >&2; exit 3") = { status = WEXITED 3; out = "out\n"; err = "err\n" }

let%test "more than a pipe holds" = String.length (run (shell "head -c 300000 /dev/zero")).out = 300_000

let%test "a program that is not there" = (run [ "no-such-program" ]).status = WEXITED 127

let%test "the environment is fennec's own with what was added" =
  (run ~env:[ ("HOME", "elsewhere") ] (shell "echo $HOME $PATH")).out = "elsewhere " ^ Sys.getenv "PATH" ^ "\n"

(* an empty file, and a program that ends well once something is in it, and badly after some seconds *)
let with_signal f =
  let file = Filename.temp_file "fennec-command" "" in
  let waits = shell (Printf.sprintf "for i in $(seq 100); do [ -s %s ] && exit 0; sleep 0.02; done; exit 1" (Filename.quote file)) in
  Fun.protect ~finally:(fun () -> Sys.remove file) (fun () -> f file waits)

let%test "one after the other, while something else is awaited [budget 10s: starts some programs]" =
  with_signal (fun file waits_for_the_second ->
      let two = start [ shell "echo 1"; shell ("echo 2 | tee " ^ Filename.quote file) ] in
      let awaited = run waits_for_the_second in
      succeeded awaited && List.map (fun (e : ended) -> e.out) (wait two) = [ "1\n"; "2\n" ])

let%test "a wait is not deaf [budget 10s: starts some programs]" =
  with_signal (fun file waits_for_three_turns ->
      let turns = ref 0 in
      while_waiting (fun () -> incr turns; if !turns = 3 then Out_channel.with_open_bin file (fun file -> output_string file "3"));
      let awaited = run waits_for_three_turns in
      while_waiting ignore;
      succeeded awaited)

let%test "a child left behind does not hold the wait up [budget 10s: hears of it at the next turn]" =
  let began = Unix.gettimeofday () in
  (run (shell "sleep 5 & echo done")).out = "done\n" && Unix.gettimeofday () -. began < 4.

let%test "ended before its time, once nobody wants it: what it said by then is there [budget 10s: starts a program]" =
  let begun = Filename.temp_file "fennec-command" "" in
  let ended = run ~unless:(fun () -> not (Sys.file_exists begun)) (shell (Printf.sprintf "echo begun; rm %s; exec sleep 30" (Filename.quote begun))) in
  ended = { status = WSIGNALED Sys.sigterm; out = "begun\n"; err = "" }

let%test "and killed, when it does not listen [budget 10s: that takes a second]" =
  (run ~unless:(fun () -> true) (shell "trap '' TERM; while :; do sleep 0.05; done")).status = WSIGNALED Sys.sigkill

let%test "a wait for something to read, or until nobody wants that any more [budget 10s: two turns]" =
  let ours, theirs = Unix.pipe ~cloexec:true () in
  let turns = ref 0 in
  let nothing = readable ~unless:(fun () -> incr turns; !turns = 2) ours in
  ignore (Unix.write_substring theirs "x" 0 1);
  let something = readable ~unless:(fun () -> incr turns; true) ours in
  List.iter Unix.close [ ours; theirs ];
  (not nothing) && something && !turns = 2

let%test "stopped: nothing runs on, the next one never starts" =
  let two = start [ shell "exec sleep 30"; shell "echo never" ] in
  let pid = (Option.get two.now).pid in
  stop_all ();
  !jobs = [] && List.length (wait two) = 1 && match Unix.kill pid 0 with () -> false | exception Unix.Unix_error _ -> true
