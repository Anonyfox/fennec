module Address = Mail_address
module Smtp = Mail_smtp

type attachment = Mail_mime.attachment = { filename : string; content_type : string; content : string }

type t = {
  from : Address.t;
  to_ : Address.t list;
  cc : Address.t list;
  bcc : Address.t list;
  reply_to : Address.t option;
  subject : string;
  text : string option;
  html : string option;
  headers : (string * string) list;
  attachments : attachment list;
}

let make ~from ?(to_ = []) ?(cc = []) ?(bcc = []) ?reply_to ~subject ?text ?html ?(headers = [])
    ?(attachments = []) () =
  { from; to_; cc; bcc; reply_to; subject; text; html; headers; attachments }

let page ?(lang = "en") ~subject view =
  let open Fur in
  let head = [ h "meta" [ attr "charset" "utf-8" ] []; h "meta" [ attr "name" "viewport"; attr "content" "width=device-width, initial-scale=1" ] []; h "title" [] [ text subject ] ] in
  document (h "html" [ attr "lang" lang ] [ h "head" [] head; h "body" [ attr "style" "margin:0" ] [ raw (Fur_email.to_email view) ] ])

(* a mail lies in no site, so its links have to say which *)
let whole ?endpoint link = if String.starts_with ~prefix:"/" link && not (String.starts_with ~prefix:"//" link) then Paw.Url.absolute ?endpoint link else link

let of_view ~from ?to_ ?cc ?bcc ?reply_to ?headers ?attachments ?lang ?endpoint ~subject view =
  let view = Fur.map_links (whole ?endpoint) view in
  make ~from ?to_ ?cc ?bcc ?reply_to ~subject ~text:(Fur_email.to_text view ^ "\n") ~html:(page ?lang ~subject view) ?headers ?attachments ()

let%test_unit "a mail of markup has a text, and links that lead somewhere" =
  Hunt_unit.with_env [ ("PAW_URL", "https://den.example") ] @@ fun () ->
  let link href = Fur.h "a" [ Fur.attr "href" href ] [ Fur.text "Look" ] in
  let mail = of_view ~from:(Address.v "a@x.com") ~subject:"1 < 2" (Fur.frag [ Fur.h "p" [] [ link "/den/7" ]; Fur.h "p" [] [ link "https://else.example/" ] ]) in
  let html = Option.get mail.html in
  Hunt_unit.check "the text" (mail.text = Some "Look:\nhttps://den.example/den/7\n\nLook:\nhttps://else.example/\n");
  Hunt_unit.check "its link" (Hunt_unit.contains html {|<a href="https://den.example/den/7">Look</a>|});
  Hunt_unit.check "its title" (Hunt_unit.contains html "<title>1 &lt; 2</title>")

type error = Invalid_message of string | Transport_error of string

let string_of_error = function
  | Invalid_message m -> "invalid message: " ^ m
  | Transport_error m -> "mail transport error: " ^ m

let to_mime m =
  Mail_mime.serialize ~from:m.from ~to_:m.to_ ~cc:m.cc ?reply_to:m.reply_to ~subject:m.subject ?text:m.text
    ?html:m.html ~headers:m.headers ~attachments:m.attachments ()

let recipients m = List.map Address.email (m.to_ @ m.cc @ m.bcc)

let validate m =
  if recipients m = [] then Error (Invalid_message "no recipients (to/cc/bcc all empty)")
  else if m.text = None && m.html = None then Error (Invalid_message "no text or html body")
  else
    match List.find_opt (fun one -> not (Address.valid one)) ((m.from :: Option.to_list m.reply_to) @ m.to_ @ m.cc @ m.bcc) with
    | Some one -> Error (Invalid_message (Printf.sprintf "%S is no address" (Address.email one)))
    | None -> Ok ()

type transport = t -> (unit, error) result

(* ---- built-in transports ---- *)

let log_transport ?(out = print_string) () : transport =
 fun m ->
  match validate m with
  | Error _ as e -> e
  | Ok () ->
    let body = match (m.text, m.html) with Some t, _ -> t | None, Some h -> h | None, None -> "" in
    let buf = Buffer.create 512 in
    Buffer.add_string buf "\n───── \xe2\x9c\x89 fennec mail (logged — MAIL_URL unset) ─────\n";
    let all addresses = String.concat ", " (List.map Address.to_string addresses) in
    Buffer.add_string buf ("From:    " ^ all [ m.from ] ^ "\n");
    Buffer.add_string buf ("To:      " ^ all m.to_ ^ "\n");
    if m.cc <> [] then Buffer.add_string buf ("Cc:      " ^ all m.cc ^ "\n");
    if m.bcc <> [] then Buffer.add_string buf ("Bcc:     " ^ all m.bcc ^ "\n");
    Buffer.add_string buf ("Subject: " ^ m.subject ^ "\n");
    if m.attachments <> [] then
      Buffer.add_string buf
        ("Attach:  " ^ String.concat ", " (List.map (fun a -> a.filename) m.attachments) ^ "\n");
    Buffer.add_string buf "\n";
    Buffer.add_string buf body;
    if m.text <> None && m.html <> None then Buffer.add_string buf "\n(— html alternative omitted from log —)";
    Buffer.add_string buf "\n──────────────────────────────────────────────\n";
    out (Buffer.contents buf);
    Ok ()

let%test "the log shows a mail as somebody reads it" =
  let shown = ref "" in
  let mail = make ~from:(Address.v ~name:"Jörg" "a@x.com") ~to_:[ Address.v "b@x.com"; Address.v "c@x.com" ] ~subject:"Schöne Grüße" ~text:"Hallo" () in
  log_transport ~out:(( := ) shown) () mail = Ok ()
  && Hunt_unit.contains !shown "From:    Jörg <a@x.com>\nTo:      b@x.com, c@x.com\nSubject: Schöne Grüße\n\nHallo\n"

let capture () : transport * (unit -> t list) =
  let sent = ref [] in
  let tr m = match validate m with Error _ as e -> e | Ok () -> sent := m :: !sent; Ok () in
  (tr, fun () -> List.rev !sent)

let%test "capture transport records sent messages; validate rejects no-recipient / no-body" =
  let tr, sent = capture () in
  let good = make ~from:(Address.v "a@x.com") ~to_:[ Address.v "b@x.com" ] ~subject:"s" ~text:"hi" () in
  let no_rcpt = make ~from:(Address.v "a@x.com") ~subject:"s" ~text:"hi" () in
  let no_body = make ~from:(Address.v "a@x.com") ~to_:[ Address.v "b@x.com" ] ~subject:"s" () in
  tr good = Ok ()
  && (match tr no_rcpt with Error (Invalid_message _) -> true | _ -> false)
  && (match tr no_body with Error (Invalid_message _) -> true | _ -> false)
  && List.length (sent ()) = 1

let domain_of (a : Address.t) =
  match String.index_opt a.Address.email '@' with
  | Some i -> String.sub a.Address.email (i + 1) (String.length a.Address.email - i - 1)
  | None -> "localhost"

let smtp_transport ~net (config : Mail_smtp.config) : transport =
 fun m ->
  match validate m with
  | Error _ as e -> e
  | Ok () ->
    (* announce the sender's domain in EHLO unless the config pins one *)
    let ehlo_domain = if config.ehlo_domain = "" then domain_of m.from else config.ehlo_domain in
    let config = { config with ehlo_domain } in
    ( match
        Mail_smtp.send ~net config ~envelope_from:(Address.email m.from) ~recipients:(recipients m)
          ~data:(to_mime m)
      with
    | Ok () -> Ok ()
    | Error msg -> Error (Transport_error msg) )

(* ---- MAIL_URL → transport ---- *)

(* "smtp(s)://[user:pass@]host[:port]". A password mostly has letters that stand there as %40; a plus is a plus. Port 465 is for TLS from
   the start and nothing else (RFC 8314), so with smtp:// both sides would wait for the other one there. *)
let config_of_url url : Mail_smtp.config =
  let after prefix = if String.starts_with ~prefix url then Some (String.sub url (String.length prefix) (String.length url - String.length prefix)) else None in
  let security, usual, rest =
    match (after "smtps://", after "smtp://") with
    | Some rest, _ -> (Mail_smtp.Implicit_tls, 465, rest)
    | _, Some rest -> (Mail_smtp.Starttls, 587, rest)
    | None, None -> failwith "it begins with smtp:// or smtps://"
  in
  let split_at i text = (String.sub text 0 i, String.sub text (i + 1) (String.length text - i - 1)) in
  let who, server = match String.rindex_opt rest '@' with Some i -> split_at i rest | None -> ("", rest) in
  let server = if String.ends_with ~suffix:"/" server then String.sub server 0 (String.length server - 1) else server in
  let host, port = Paw.Dial.place ~usual server in
  let decoded text = Paw.Http.percent_decode (String.concat "%2B" (String.split_on_char '+' text)) in
  let user, pass =
    match String.index_opt who ':' with
    | Some i -> let user, pass = split_at i who in (Some (decoded user), Some (decoded pass))
    | None when who = "" -> (None, None)
    | None -> failwith "there is a user in it, but no password: smtp://user:password@host"
  in
  { host; port; security = (if port = 465 then Implicit_tls else security); user; pass; ehlo_domain = "" }

let%test_unit "what a MAIL_URL says" =
  let is url security host port who =
    let c = config_of_url url in
    Hunt_unit.check url (c.security = security && c.host = host && c.port = port && (match who with Some (user, pass) -> c.user = Some user && c.pass = Some pass | None -> c.user = None && c.pass = None))
  in
  is "smtp://user:p%40ss+1@mail.example.com" Starttls "mail.example.com" 587 (Some ("user", "p@ss+1"));
  is "smtps://mail.example.com:2465/" Implicit_tls "mail.example.com" 2465 None;
  is "smtp://a%40b.example:x:y@[::1]:25" Starttls "::1" 25 (Some ("a@b.example", "x:y"));
  is "smtp://mail.example.com:465" Implicit_tls "mail.example.com" 465 None;
  let refused url why = Hunt_unit.check_raises url (fun e -> e = Failure why) (fun () -> config_of_url url) in
  refused "https://mail.example.com" "it begins with smtp:// or smtps://";
  refused "smtp://mail.example.com:smtp" {|"smtp" is no port|};
  refused "smtp://mail.example.com:587?tls=no" {|"587?tls=no" is no port|};
  refused "smtp://" {|"" is no host that can be called (one with other letters is written as xn--…)|};
  refused "smtp://user@mail.example.com" "there is a user in it, but no password: smtp://user:password@host"

let transport_of_env ~net () : transport =
  match Option.map String.trim (Sys.getenv_opt "MAIL_URL") with
  | None | Some "" -> log_transport ()
  | Some url -> (
    match config_of_url url with
    | config -> smtp_transport ~net config
    | exception Failure why -> invalid_arg ("MAIL_URL cannot be used: " ^ why) (* and not what it is, for it has a password in it *))

(* ---- the ambient transport ---- *)

let _transport : transport option ref = ref None
let _hooks : (t -> bool) list ref = ref []
let _dev_capture : (t -> unit) option ref = ref None
let set_transport tr = _transport := Some tr
let on_before_send f = _hooks := f :: !_hooks
let set_dev_capture f = _dev_capture := Some f
let clear_dev_capture () = _dev_capture := None
let boot ~net () = if Option.is_none !_transport then set_transport (transport_of_env ~net ())

(* the effects-outbox seam: when a deferred-send hook is installed ({!Fennec.serve} wires the durable
   outbox), a message it ACCEPTS (returns [true]) is taken by it — recorded, and delivered by its worker —
   instead of being sent inline. Default: no-op, so every send stays inline. *)
let _deferred : (later:bool -> t -> bool) ref = ref (fun ~later:_ _ -> false)
let set_deferred_send f = _deferred := f

(* the one place a message leaves: the transport, and then the dev-capture tee, so the dev mailbox shows exactly what was DELIVERED — a
   workflow mail whose transaction rolled back never appears, nor one that the mail server did not take *)
let deliver m =
  let sent = match !_transport with Some tr -> tr m | None -> log_transport () m in
  (match (sent, !_dev_capture) with
  | Ok (), Some show -> ( try show m with Eio.Cancel.Cancelled _ as e -> raise e | _ -> ())
  | _ -> ());
  sent

let%test "what the mail server does not take is not shown as delivered, however often it is tried" =
  let seen = ref 0 and away = Error (Transport_error "away") in
  set_transport (fun _ -> away);
  set_dev_capture (fun _ -> incr seen);
  let m = make ~from:(Address.v "a@x.com") ~to_:[ Address.v "b@x.com" ] ~subject:"s" ~text:"hi" () in
  let tried = [ deliver m; deliver m ] in
  clear_dev_capture ();
  tried = [ away; away ] && !seen = 0

(* one that can never be sent is told to whoever sends it, and not to the outbox, which would try for days *)
let hand_in ~later m =
  match validate m with
  | Error _ as refused -> refused
  | Ok () ->
    if not (List.for_all (fun h -> h m) !_hooks) then Ok () (* a before-send hook dropped it *)
    else
      (* The durable outbox calls [deliver]. If a server ends in the middle of that, the mail goes once more, and with the same
         Message-ID a mailbox knows that it has it already. *)
      let m = { m with headers = Mail_mime.with_id ~from:m.from m.headers } in
      if !_deferred ~later m then Ok () else deliver m

let send m = hand_in ~later:false m

let%test "set_dev_capture tees a copy to the observer AND still runs the ambient transport" =
  let seen = ref [] in
  let delivered, sent = capture () in
  set_transport delivered;
  set_dev_capture (fun m -> seen := m :: !seen);
  let m = make ~from:(Address.v "a@x.com") ~to_:[ Address.v "b@x.com" ] ~subject:"s" ~text:"hi" () in
  let r = send m in
  clear_dev_capture ();
  set_transport delivered;
  (* the tee saw it AND the transport delivered it — both, not either *)
  r = Ok () && List.length !seen = 1 && List.length (sent ()) = 1

let%test "a deferred (workflow) mail is captured only when the outbox DELIVERS it, never at send" =
  let seen = ref 0 in
  let delivered, sent = capture () in
  set_transport delivered;
  set_dev_capture (fun _ -> incr seen);
  set_deferred_send (fun ~later:_ _ -> true);
  let m = make ~from:(Address.v "a@x.com") ~to_:[ Address.v "b@x.com" ] ~subject:"s" ~text:"hi" () in
  let queued = send m in
  let at_send = !seen in
  let r = deliver m in
  set_deferred_send (fun ~later:_ _ -> false);
  clear_dev_capture ();
  queued = Ok () && at_send = 0 && r = Ok () && !seen = 1 && List.length (sent ()) = 1

let%test "a mail of the outbox has the same Message-ID, however often it is sent" =
  let kept = ref [] in
  set_deferred_send (fun ~later:_ m -> kept := [ m; m ]; true);
  let made = send (make ~from:(Address.v "a@x.com") ~to_:[ Address.v "b@x.com" ] ~subject:"s" ~text:"hi" ()) in
  set_deferred_send (fun ~later:_ _ -> false);
  let id mail = List.filter (String.starts_with ~prefix:"Message-ID: ") (String.split_on_char '\n' (to_mime mail)) in
  made = Ok () && match List.map id !kept with [ [ one ]; [ other ] ] -> one = other && String.ends_with ~suffix:"@x.com>\r" one | _ -> false

let%test "on_before_send returning false drops the message via the ambient send" =
  let tr, sent = capture () in
  set_transport tr;
  on_before_send (fun m -> m.subject <> "drop me");
  let mk subject = make ~from:(Address.v "a@x.com") ~to_:[ Address.v "b@x.com" ] ~subject ~text:"x" () in
  let kept = send (mk "keep") and dropped = send (mk "drop me") in
  kept = Ok () && dropped = Ok () && List.length (sent ()) = 1

let send_later m = hand_in ~later:true m

let post m =
  match send_later m with
  | Ok () -> ()
  | Error e -> Printf.eprintf "fennec: the mail %S is not sent: %s\n%!" m.subject (string_of_error e)
