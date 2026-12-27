(* See prompt.mli. *)

module Client = Fennec_console.Console_client
module Repl = Fennec_console.Repl
module Paths = Fennec_console.Paths

(* [app]: none where it runs for somebody else. [keyboard]: how the terminal was *)
type t = { ui : Ui.t; client : Client.t; session : Repl.t; app : Console_app.t option; keyboard : Unix.terminal_io option; mutable is_told_old : bool; mutable is_open : bool }

let close t =
  if t.is_open then begin
    t.is_open <- false;
    Option.iter (fun was -> try Unix.tcsetattr Unix.stdin TCSANOW was with Unix.Unix_error _ -> ()) t.keyboard;
    Ui.commit_prompt t.ui;
    Client.close t.client;
    Option.iter Console_app.stop t.app
  end

(* each key as it is typed, for the line is drawn here *)
let take_keyboard () =
  match Unix.tcgetattr Unix.stdin with
  | was ->
    Unix.tcsetattr Unix.stdin TCSANOW { was with c_icanon = false; c_echo = false; c_isig = false; c_icrnl = false; c_ixon = false; c_vmin = 1; c_vtime = 0 };
    Some was
  | exception Unix.Unix_error _ -> None

let join ui app socket =
  match Client.connect socket with
  | exception Unix.Unix_error _ ->
    Ui.notice ui Warn "--console: could not connect to the app's console";
    Option.iter Console_app.stop app;
    None
  | client ->
    let keyboard = take_keyboard () in
    let lines ~is_error:_ text = List.iter (fun line -> if String.trim line <> "" then Ui.app ui ("  " ^ line)) (String.split_on_char '\n' text) in
    let sink : Repl.sink =
      { banner = (fun banner -> Ui.notice ui Info ("console ready · open " ^ String.concat " " banner.opened));
        output = lines;
        prompt = (fun line ~cursor -> Ui.set_prompt ui line ~cursor);
        commit = (fun () -> Ui.commit_prompt ui);
        notice = Ui.notice ui Info }
    in
    let session = Repl.create ~client ~sink () in
    Client.send client (Console_protocol.Hello { cols = 80 });
    Repl.render_prompt session;
    let t = { ui; client; session; app; keyboard; is_told_old = false; is_open = true } in
    Ending.add (fun () -> close t);
    Some t

(* the data on disk is the dev server's, and the endpoint for mongosh stays with that *)
let start ui ~root ~settings program =
  let database = Option.map Paths.without_endpoint (Sys.getenv_opt "MONGO_URL") in
  let socket = Paths.socket ~root ~db:(Option.value database ~default:"") in
  if Console_app.answers socket then join ui None socket
  else
    match Console_app.start ?database ~settings program ~socket with
    | Ok app -> join ui (Some app) socket
    | Error said ->
      Ui.notice ui Warn "--console: the app's console did not start";
      List.iter (Ui.app ui) (String.split_on_char '\n' said);
      None

let fd t = Client.fd t.client

let turn t =
  let over level why = close t; Ui.notice t.ui level why; `Closed in
  match Repl.turn t.session ~wait:0. with
  | `Ok -> `Open
  | `Interrupt -> Ending.now ()
  | `Quit -> over Info "the console is closed (Ctrl-C ends fennec dev)"
  | `Closed -> over Warn "the console has ended"

let is_old t =
  if not t.is_told_old then begin
    t.is_told_old <- true;
    Ui.notice t.ui Info "the console still has the code from before this change (Ctrl-D closes it, and `fennec console` opens one with the new code)"
  end
