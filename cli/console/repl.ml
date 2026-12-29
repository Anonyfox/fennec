(* See repl.mli. The session glues Editor + Console_client + a sink; [run] is the standalone terminal
   loop. The print-above-prompt rendering lives in the [Direct] sink. *)

module P = Console_protocol

type sink = {
  banner : P.banner -> unit;
  output : is_error:bool -> string -> unit;
  prompt : string -> cursor:int -> unit;
  commit : unit -> unit;
  notice : string -> unit;
}

type running = { id : int; mutable asked_to_end : float option (* by Ctrl-C, at this time *) }

type t = {
  client : Console_client.t;
  editor : Editor.t;
  sink : sink;
  prompt_str : string;
  mutable last_id : int;
  mutable engine : int option; (* its process *)
  mutable running : running option; (* the phrase that is evaluated *)
  typed_ahead : string Queue.t; (* the phrases after it: one may use what the one before it defines *)
  mutable unfinished : string; (* the beginning of a line that the app prints *)
}

let create ~client ~sink ?(prompt = "fennec\xc2\xbb ") () =
  { client; editor = Editor.create (); sink; prompt_str = prompt; last_id = 0; engine = None; running = None;
    typed_ahead = Queue.create (); unfinished = "" }

let render_prompt s =
  s.sink.prompt (s.prompt_str ^ Editor.buffer s.editor) ~cursor:(String.length s.prompt_str + Editor.cursor s.editor)

let next_id s = s.last_id <- s.last_id + 1; s.last_id

let evaluate s phrase =
  if s.running <> None then Queue.add phrase s.typed_ahead
  else begin
    let id = next_id s in
    s.running <- Some { id; asked_to_end = None };
    Console_client.send s.client (P.Eval { id; phrase })
  end

(* The engine hears of it when the phrase lets something else run. One that has not for so long only counts: a signal
   ends it. *)
let deaf = 0.3

let interrupt s =
  Queue.clear s.typed_ahead;
  Option.iter (fun r -> r.asked_to_end <- Some (Unix.gettimeofday ()); Console_client.send s.client (P.Cancel { id = r.id })) s.running

let insist s =
  match s.running, s.engine with
  | Some ({ asked_to_end = Some since; _ } as running), Some engine when Unix.gettimeofday () -. since > deaf ->
    running.asked_to_end <- None;
    (try Unix.kill engine Sys.sigint with Unix.Unix_error _ -> ())
  | _ -> ()

let feed_key s (key : Key.t) : [ `Ok | `Quit | `Interrupt ] =
  match Editor.feed s.editor key with
  | Editor.Edited -> render_prompt s; `Ok
  | Editor.Nothing -> `Ok
  | Editor.Clear -> s.sink.notice "\027[2J\027[H"; render_prompt s; `Ok
  | Editor.Submit phrase ->
    s.sink.commit (); (* freeze the on-screen "prompt ^ phrase" line *)
    evaluate s phrase;
    render_prompt s;
    `Ok
  | Editor.Interrupt when s.running <> None -> interrupt s; `Ok
  | Editor.Interrupt when Editor.buffer s.editor = "" -> `Interrupt
  | Editor.Interrupt -> Editor.set s.editor ""; render_prompt s; `Ok
  | Editor.Eof -> `Quit
  | Editor.Complete prefix -> Console_client.send s.client (P.Complete { id = next_id s; prefix }); `Ok

let%fixture recording_sink log =
  { banner = (fun b -> log := Printf.sprintf "banner:%s" b.backend :: !log);
    output = (fun ~is_error text -> log := Printf.sprintf "%s:%s" (if is_error then "error" else "out") text :: !log);
    prompt = (fun line ~cursor:_ -> log := ("prompt:" ^ line) :: !log);
    commit = (fun () -> log := "commit" :: !log);
    notice = (fun m -> log := ("notice:" ^ m) :: !log) }

(* a session without a real socket: only the editor and the sink are exercised *)
let%fixture without_engine log = create ~client:(Obj.magic ()) ~sink:(recording_sink log) ~prompt:"» " ()

let%test "Ctrl-C clears what is typed; with nothing typed and nothing running it is the caller's" =
  let session = without_engine (ref []) in
  Editor.set session.editor "1 +";
  feed_key session (Key.Ctrl 'c') = `Ok && Editor.buffer session.editor = "" && feed_key session (Key.Ctrl 'c') = `Interrupt

(* what the app has printed, line by line; [all] of it when nothing comes after it *)
let show_printed s ~all text =
  let text = s.unfinished ^ text in
  let ready = if all then String.length text else match String.rindex_opt text '\n' with Some i -> i + 1 | None -> 0 in
  s.unfinished <- String.sub text ready (String.length text - ready);
  if ready > 0 then begin
    let ends_a_line = text.[ready - 1] = '\n' in
    s.sink.output ~is_error:false (String.sub text 0 (if ends_a_line then ready - 1 else ready));
    render_prompt s
  end

let%test "what the app prints is shown line by line, and all of it before a result" =
  let log = ref [] in
  let session = without_engine log in
  let shown () = let lines = List.filter (String.starts_with ~prefix:"out:") (List.rev !log) in log := []; lines in
  show_printed session ~all:false "one\ntwo\nthr";
  let first = shown () in
  show_printed session ~all:false "";
  let nothing = shown () in
  show_printed session ~all:true "ee";
  first = [ "out:one\ntwo" ] && nothing = [] && shown () = [ "out:three" ]

let feed_replies s (replies : P.reply list) =
  List.iter
    (fun (r : P.reply) ->
      match r with
      | P.Banner b -> s.engine <- Some b.pid; s.sink.banner b; render_prompt s
      | P.Output { text; is_error; _ } -> s.sink.output ~is_error text; render_prompt s
      | P.Done _ -> s.running <- None; Option.iter (evaluate s) (Queue.take_opt s.typed_ahead); render_prompt s
      | P.Completions { items; _ } -> (
        match items with
        | [] -> ()
        | [ one ] -> Editor.replace_leaf s.editor one; render_prompt s
        | many -> s.sink.notice (String.concat "   " many); render_prompt s))
    replies

let%test "a completion of one candidate is applied to the buffer's leaf" =
  let dummy = without_engine (ref []) in
  Editor.set dummy.editor "Pulse.fi";
  feed_replies dummy [ P.Completions { id = 1; items = [ "find" ] } ];
  Editor.buffer dummy.editor = "Pulse.find"

let%test "engine output is rendered and the prompt redrawn" =
  let log = ref [] in
  let dummy = without_engine log in
  feed_replies dummy [ P.Output { id = 2; text = "- : int = 2"; is_error = false }; P.Done { id = 2 } ];
  List.mem "out:- : int = 2" !log

(* ── one turn: whatever has come from the engine, the app and the keyboard ───────────────────────── *)

let typed () =
  let buf = Bytes.create 4096 in
  match Unix.read Unix.stdin buf 0 (Bytes.length buf) with
  | 0 | (exception Unix.Unix_error _) -> None (* nobody types any more *)
  | n -> Some (Key.parse (Bytes.sub_string buf 0 n))

let feed_keys s = function
  | None -> `Quit
  | Some keys -> List.fold_left (fun said key -> if said = `Ok then feed_key s key else said) `Ok keys

let%test "phrases typed ahead go out one after the other, and Ctrl-C drops them" =
  let ours, theirs = Unix.socketpair Unix.PF_UNIX Unix.SOCK_STREAM 0 in
  let session = create ~client:(Console_client.over ours) ~sink:(recording_sink (ref [])) () in
  let requests = P.Reader.for_requests () in
  let sent () =
    let buf = Bytes.create 4096 in
    (match Unix.select [ theirs ] [] [] 0. with
     | [], _, _ -> ()
     | _ -> P.Reader.feed requests (Bytes.sub_string buf 0 (Unix.read theirs buf 0 4096)));
    let rec all () = match P.Reader.next requests with Some r -> r :: all () | None -> [] in
    all ()
  in
  let types text = ignore (feed_keys session (Some (Key.parse text))) in
  types "let a = 1\r"; types "a + 1\r"; types "a + 2\r";
  let first = sent () in
  feed_replies session [ P.Done { id = 1 } ];
  let second = sent () in
  types "\003";
  let ended = sent () in
  feed_replies session [ P.Done { id = 2 } ];
  let nothing = sent () in
  List.iter Unix.close [ ours; theirs ];
  first = [ P.Eval { id = 1; phrase = "let a = 1" } ] && second = [ P.Eval { id = 2; phrase = "a + 1" } ]
  && ended = [ P.Cancel { id = 2 } ] && nothing = []

let turn ?(keyboard = true) s ~wait =
  let fd = Console_client.fd s.client in
  let ready =
    match Unix.select (if keyboard then [ Unix.stdin; fd ] else [ fd ]) [] [] wait with
    | ready, _, _ -> ready
    | exception Unix.Unix_error (Unix.EINTR, _, _) -> []
  in
  let answers = List.mem fd ready in
  (* a phrase has printed all it prints before it is answered *)
  show_printed s ~all:answers (Console_client.printed s.client);
  insist s;
  match if answers then Console_client.receive s.client else `Replies [] with
  | `Closed -> `Closed
  | `Replies replies ->
    feed_replies s replies;
    if List.mem Unix.stdin ready then (feed_keys s (typed ()) :> [ `Ok | `Interrupt | `Quit | `Closed ]) else `Ok

(* ── the standalone terminal renderer (print-above-prompt) ───────────────────────────────────────── *)

module Direct = struct
  type state = { tty : Tty.t; mutable typed : (string * int) option (* the prompt on the screen, and the cursor in it *) }

  let erase st =
    Option.iter (fun (line, cursor) -> print_string (Tty.cr ^ Tty.cursor_up (snd (Tty.input st.tty line ~cursor)) ^ Tty.erase_below)) st.typed;
    st.typed <- None

  let put st s = erase st; print_string s; print_string "\r\n"; flush stdout

  let banner_line (tty : Tty.t) ~app (b : P.banner) =
    let c = Tty.sgr tty in
    Printf.sprintf "%s   %s %s   %s %s"
      (c "1;38;5;173" ("🦊 " ^ app ^ " console"))
      (c "2" "data") (c "36" b.backend)
      (c "2" "open") (c "36" (String.concat " " b.opened))

  let make tty ~app : sink =
    let st = { tty; typed = None } in
    let c = Tty.sgr tty in
    let paint = c "38;5;173" in
    {
      banner = (fun b -> put st (banner_line tty ~app b));
      output = (fun ~is_error text -> List.iter (fun l -> put st (if is_error then c "31" l else l)) (String.split_on_char '\n' text));
      notice = (fun msg -> put st (c "2" msg));
      commit = (fun () -> Option.iter (fun (line, _) -> put st (paint line)) st.typed);
      prompt =
        (fun line ~cursor ->
          erase st;
          print_string (fst (Tty.input ~paint tty line ~cursor));
          st.typed <- Some (line, cursor);
          flush stdout);
    }
end

(* ── raw mode ────────────────────────────────────────────────────────────────────────────────────── *)

let with_raw_mode f =
  let saved = Unix.tcgetattr Unix.stdin in
  let raw =
    { saved with
      c_icanon = false; (* char-by-char *)
      c_echo = false; (* we render the line ourselves *)
      c_isig = false; (* Ctrl-C/Z arrive as bytes — the editor owns them *)
      c_icrnl = false; (* CR stays CR (=13) *)
      c_ixon = false; (* no flow-control capture of Ctrl-S/Q *)
      c_opost = false; (* no output post-processing — our \r\n are literal *)
      c_vmin = 1;
      c_vtime = 0 }
  in
  Unix.tcsetattr Unix.stdin Unix.TCSANOW raw;
  Fun.protect ~finally:(fun () -> try Unix.tcsetattr Unix.stdin Unix.TCSANOW saved with _ -> ()) f

let run ~app ~sock_path =
  let tty = Tty.detect () in
  let client = Console_client.connect sock_path in
  Fun.protect ~finally:(fun () -> Console_client.close client) @@ fun () ->
  Console_client.send client (P.Hello { cols = tty.width () });
  let session = create ~client ~sink:(Direct.make tty ~app) () in
  render_prompt session;
  let rec go () = match turn session ~wait:0.2 with `Ok | `Interrupt -> go () | (`Quit | `Closed) as over -> over in
  let over = with_raw_mode go in
  print_endline (if over = `Closed then "\nthe app has ended" else "")

(* No terminal: what `fennec console --eval` and a script in a pipe run. One phrase after the other, up to the first that fails. The
   first Ctrl-C ends the phrase, a second one does what it would do anywhere. *)
let eval_all ~sock_path next =
  let client = Console_client.connect sock_path in
  Fun.protect ~finally:(fun () -> Console_client.close client) @@ fun () ->
  Console_client.send client (P.Hello { cols = 100 });
  let fine = ref true in
  let output ~is_error text = if is_error then (fine := false; prerr_endline text) else print_endline text in
  let session = create ~client ~sink:{ banner = ignore; output; prompt = (fun _ ~cursor:_ -> ()); commit = ignore; notice = ignore } () in
  let rec answered () =
    match turn ~keyboard:false session ~wait:0.1 with
    | `Closed -> output ~is_error:true "the app ended before the phrase did"
    | `Ok | `Quit | `Interrupt -> if session.running <> None then answered ()
  in
  let one phrase =
    let before = ref Sys.Signal_default in
    before := Sys.signal Sys.sigint (Sys.Signal_handle (fun _ -> Sys.set_signal Sys.sigint !before; interrupt session));
    Fun.protect ~finally:(fun () -> Sys.set_signal Sys.sigint !before) (fun () -> evaluate session phrase; answered ())
  in
  let rec go () = if !fine then Option.iter (fun phrase -> one phrase; go ()) (next ()) in
  go ();
  !fine

let eval_once ~sock_path phrase = eval_all ~sock_path (Seq.to_dispenser (Seq.return phrase))

(* a mistake is told with the line of the script that it is in *)
let eval_script ~sock_path script =
  let phrases = Phrases.of_reader (fun () -> In_channel.input_char script) in
  eval_all ~sock_path (fun () -> Option.map (fun (line, phrase) -> Printf.sprintf "# %d \"stdin\"\n%s" line phrase) (Phrases.next phrases))
