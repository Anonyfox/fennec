(* The client for mails against a mail server of its own: what it says, to whom, and that it hangs up. *)

module Mail = Fennec_mail
module Smtp = Mail.Smtp

let failed = ref false

let is what ~expected got =
  if got <> expected then begin
    failed := true;
    let lines = String.concat "\n    " in
    Printf.eprintf "mail/smtp FAIL: %s\n  expected\n    %s\n  got\n    %s\n%!" what (lines expected) (lines got)
  end

(* the port of the server is another one each time *)
let without_port = Str.global_replace (Str.regexp "mail\\.test:[0-9]+") "mail.test"

(* what [work] comes to, and what it writes to the log *)
let logged work =
  let file = Filename.temp_file "fennec-mail" ".log" in
  let real = Unix.dup Unix.stderr and log = Unix.openfile file [ O_WRONLY ] 0 in
  Unix.dup2 log Unix.stderr;
  let result = Fun.protect work ~finally:(fun () -> flush stderr; Unix.dup2 real Unix.stderr; Unix.close real; Unix.close log) in
  let written = In_channel.with_open_bin file In_channel.input_all in
  Sys.remove file;
  (result, [ without_port written ])

(* ---- the server ---- *)

type flow = [ Eio.Flow.two_way_ty | Eio.Resource.close_ty ] Eio.Resource.t

(* One connection. [says] answers a line, or leaves it to the usual with "", or hangs up by raising Exit. [note] gets what is heard. *)
let serve ?tls ~call ~says ~note connection =
  let rec talk (flow : flow) =
    let lines = Eio.Buf_read.of_flow ~max_size:1_000_000 flow in
    let hear () = let line = Eio.Buf_read.line lines in note line; line in
    let say text = Eio.Flow.copy_string (text ^ "\r\n") flow in
    let rec mail () = if hear () <> "." then mail () in
    let rec go_on () =
      let line = hear () in
      match (says line, line) with
      | "", "STARTTLS" -> say "220 go on"; talk (Tls_eio.server_of_flow (Option.get tls) flow :> flow)
      | "", "DATA" -> say "354 go on"; mail (); say "250 taken"; go_on ()
      | "", "QUIT" -> say "221 bye"; go_on ()
      | "", _ -> say "250 fine"; go_on ()
      | answer, _ -> say answer; go_on ()
    in
    go_on ()
  in
  (try Eio.Flow.copy_string (call ^ "\r\n") connection; talk (connection :> flow) with
  | End_of_file -> note "(hung up)"
  | Exit -> ()
  | Eio.Io _ | Tls_eio.Tls_alert _ | Tls_eio.Tls_failure _ -> note "(broken off)");
  Eio.Flow.close connection

let offers what line = if String.starts_with ~prefix:"EHLO " line then "250-mail.test greets you\r\n250-SIZE 1000000\r\n250 " ^ what else ""

let here = "\127\000\000\001"
let near = "\192\168\001\007"
let far = "\203\000\113\007"

(* What [client ~net ~port] comes to beside such a server, which is at [address] as far as the client knows, and what the server has
   heard, line by line. *)
let beside env ?tls ?(call = "220 mail.test ESMTP") ?(address = here) ?(says = fun _ -> "") client =
  let net = Eio.Stdenv.net env in
  Eio.Time.with_timeout_exn (Eio.Stdenv.clock env) 10. @@ fun () ->
  Eio.Switch.run @@ fun sw ->
  let socket = Eio.Net.listen ~sw ~backlog:1 ~reuse_addr:true net (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0)) in
  let place = Eio.Net.listening_addr socket in
  let port = match place with `Tcp (_, port) -> port | `Unix _ -> assert false in
  let made_up = Eio_mock.Net.make "net" in
  let each_time action = List.init 5 (fun _ -> action) in
  Eio_mock.Net.on_getaddrinfo made_up (each_time (`Return [ `Tcp (Eio.Net.Ipaddr.of_raw address, port) ]));
  Eio_mock.Net.on_connect made_up (each_time (`Run (fun () -> Eio.Net.connect ~sw net place)));
  let heard = ref [] and talks = ref false in
  let note what = heard := what :: !heard in
  Eio.Fiber.fork_daemon ~sw (fun () ->
      while true do
        let connection, _ = Eio.Net.accept ~sw socket in
        talks := true;
        serve ?tls ~call ~says ~note connection;
        talks := false
      done;
      `Stop_daemon);
  let outcome = client ~net:made_up ~port in
  let rec hung_up tries = if !talks then if tries = 0 then note "(does not hang up)" else (Eio_unix.sleep 0.01; hung_up (tries - 1)) in
  hung_up 200;
  without_port outcome :: List.rev !heard

(* ---- a mail ---- *)

let ada = "ada@example.com"

let send ?authenticator ?user ?(security = Smtp.Starttls) ?(to_ = [ ada ]) () ~net ~port =
  let config = { Smtp.host = "mail.test"; port; security; user; pass = Option.map (fun _ -> "s3cret") user; ehlo_domain = "acme.test" } in
  match Smtp.send ~net ?authenticator config ~envelope_from:"no-reply@acme.test" ~recipients:to_ ~data:"Subject: Hi\r\n\r\n.hidden\r\nbye" with
  | Ok () -> "sent"
  | Error why -> why

let hello = "EHLO acme.test"
let from = "MAIL FROM:<no-reply@acme.test>"
let mail = [ "DATA"; "Subject: Hi"; ""; "..hidden"; "bye"; "." ]
let to_ who = "RCPT TO:<" ^ who ^ ">"
let gone = [ "QUIT"; "(hung up)" ]
let password = "AUTH PLAIN " ^ Base64.encode_string "\000user\000s3cret"

let one_mail env =
  is "a mail, and the connection is closed" (beside env (send ())) ~expected:((("sent" :: hello :: from :: [ to_ ada ]) @ mail) @ gone);
  is "a server that wants no mails" (beside env ~call:"554 5.7.1 not from you" (send ())) ~expected:[ "mail.test answers the call with: 554 5.7.1 not from you"; "(hung up)" ];
  is "one that is none" (beside env ~call:"HTTP/1.1 400 Bad Request" (send ())) ~expected:[ "mail.test speaks no SMTP here: it says \"HTTP/1.1 400 Bad Request\""; "(hung up)" ];
  is "one that does not stop" (beside env ~says:(offers (String.concat "\r\n250 " [ String.make 70_000 'x' ])) (send ())) ~expected:[ "mail.test says more than 64 KB at once"; hello; "(broken off)" ];
  is "one that hangs up" (beside env ~says:(fun line -> if line = "DATA" then raise Exit else "") (send ())) ~expected:[ "mail.test has ended the connection"; hello; from; to_ ada; "DATA" ]

let who_gets_it env =
  let bob = "bob@example.com" and eve = "eve@example.com" and dan = "dan@example.com" in
  let nobody line = if line = to_ bob then "550 5.1.1 no such user" else "" in
  is "somebody who is not there" (beside env ~says:nobody (send ~to_:[ bob ] ()))
    ~expected:[ "mail.test takes no mail for bob@example.com: 550 5.1.1 no such user"; hello; from; to_ bob; "(hung up)" ];
  (* two at once *)
  let room = ref 2 in
  let says line =
    if line = from then room := 2;
    if not (String.starts_with ~prefix:"RCPT" line) || line = to_ bob then nobody line else if !room = 0 then "452 4.5.3 too many recipients" else (decr room; "")
  in
  let everybody = send ~to_:[ ada; bob; eve; dan ] () in
  let first = ([ "sent"; hello; from; to_ ada; to_ bob; to_ eve; to_ dan ] @ mail) @ gone in
  let heard, log = logged (fun () -> beside env ~says everybody) in
  is "more than it takes at once" heard ~expected:(((first @ [ hello; from; to_ dan ]) @ mail) @ gone);
  is "whom it did not take is in the log" log
    ~expected:[ "fennec: mail: mail.test has taken a mail, but not for everybody: bob@example.com: 550 5.1.1 no such user\n" ];
  let connections = ref 0 in
  let says line = if line = hello then incr connections; if !connections = 2 then raise Exit else says line in
  let heard, log = logged (fun () -> beside env ~says everybody) in
  is "nobody gets it twice" heard ~expected:(first @ [ hello ]);
  is "and what became of the others" log
    ~expected:
      [ "fennec: mail: mail.test has taken a mail, but not for everybody: bob@example.com: 550 5.1.1 no such user; mail.test has ended the connection\n" ]

let a_password env =
  let signed_in = send ~user:"user" () and mail = (from :: to_ ada :: mail) @ gone in
  let says line = if line = password then "235 welcome" else offers "AUTH PLAIN LOGIN" line in
  is "on this machine" (beside env ~says signed_in) ~expected:([ "sent"; hello; password ] @ mail);
  is "in a network of its own" (beside env ~address:near ~says signed_in) ~expected:([ "sent"; hello; password ] @ mail);
  is "over the internet, and it could be read on the way" (beside env ~address:far ~says signed_in)
    ~expected:
      [ "mail.test offers no TLS, and the password is not sent to it in plain text: smtps:// is for a server that has TLS from the start"; hello;
        "(hung up)" ];
  let says line = match line with "AUTH LOGIN" | "dXNlcg==" -> "334 go on" | "czNjcmV0" -> "235 welcome" | _ -> offers "AUTH LOGIN" line in
  is "in two parts" (beside env ~says signed_in) ~expected:([ "sent"; hello; "AUTH LOGIN"; "dXNlcg=="; "czNjcmV0" ] @ mail);
  let says line = if line = password then "535 5.7.8 no" else offers "AUTH PLAIN" line in
  is "a wrong one, and the log does not show it" (beside env ~says signed_in) ~expected:[ "mail.test answers the password with: 535 5.7.8 no"; hello; password; "(hung up)" ];
  is "nobody wants one" (beside env signed_in)
    ~expected:[ "mail.test takes no password, neither with AUTH PLAIN nor with AUTH LOGIN: a MAIL_URL for it has none"; hello; "(hung up)" ]

let self_signed host =
  let ok = function Ok it -> it | Error _ -> failwith "no certificate" in
  let key = X509.Private_key.generate `P256 in
  let now = Ptime_clock.now () in
  let valid_until = Option.get (Ptime.add_span now (Ptime.Span.of_int_s 3600)) in
  let extensions = X509.Extension.(singleton Subject_alt_name (false, X509.General_name.(singleton DNS [ host ]))) in
  let own = ok (X509.Signing_request.sign (ok (X509.Signing_request.create [] key)) ~valid_from:now ~valid_until ~extensions key []) in
  (own, ok (Tls.Config.server ~certificates:(`Single ([ own ], key)) ()))

let over_tls env =
  let own, tls = self_signed "mail.test" in
  let authenticator = X509.Authenticator.cert_fingerprint ~time:(fun () -> None) ~hash:`SHA256 ~fingerprint:(X509.Certificate.fingerprint `SHA256 own) in
  let says = offers "STARTTLS\r\n250 AUTH PLAIN" and mail = (from :: to_ ada :: mail) @ gone in
  let says line = if line = password then "235 welcome" else String.concat "250-STARTTLS" (Str.split_delim (Str.regexp_string "250 STARTTLS") (says line)) in
  let signed_in = send ~authenticator ~user:"user" () in
  is "as soon as it is offered" (beside env ~tls ~address:far ~says signed_in) ~expected:([ "sent"; hello; "STARTTLS"; hello; password ] @ mail);
  is "on this machine nobody is in between" (beside env ~tls ~says signed_in) ~expected:([ "sent"; hello; password ] @ mail);
  match beside env ~tls ~address:far ~says (send ~user:"user" ()) with
  | why :: heard ->
    is "of nobody that this machine trusts" [ String.sub why 0 50 ] ~expected:[ "mail.test has a certificate that is not accepted: " ];
    is "and it hears no password" heard ~expected:[ hello; "STARTTLS"; "(broken off)" ]
  | [] -> assert false

(* ---- from a setting to a mail ---- *)

let set_to url = Unix.putenv "MAIL_URL" url

let all_the_way env =
  let sent =
    beside env ~says:(offers "AUTH PLAIN") @@ fun ~net ~port ->
    set_to (Printf.sprintf "smtp://user:s3cret@mail.test:%d" port);
    Mail.boot ~net ();
    let mail =
      Mail.make ~from:(Mail.Address.v ~name:"Acme" "no-reply@acme.test") ~to_:[ Mail.Address.v ada ] ~bcc:[ Mail.Address.v "bob@example.com" ] ~subject:"Verify"
        ~text:"click https://acme.test/v/abc" ()
    in
    match Mail.send mail with Ok () -> "sent" | Error why -> Mail.string_of_error why
  in
  let about name = List.filter (String.starts_with ~prefix:name) sent in
  is "it has arrived" ~expected:[ "sent"; hello; password; from; to_ ada; to_ "bob@example.com" ] (List.filteri (fun i _ -> i < 6) sent);
  is "whose it is" (about "From: " @ about "To: " @ about "Bcc: " @ about "Subject: ") ~expected:[ "From: Acme <no-reply@acme.test>"; "To: ada@example.com"; "Subject: Verify" ];
  is "what it says" (about "Y2xpY2s") ~expected:[ Base64.encode_string "click https://acme.test/v/abc" ];
  (* it is there already, and what an app has set itself would be, too *)
  let net = Eio_mock.Net.make "net" in
  set_to "smtp://user:s3cret@mail.test:x";
  Mail.boot ~net ();
  is "a setting that is none, without the password" ~expected:[ {|MAIL_URL cannot be used: "x" is no port|} ]
    [ (match Mail.set_transport (Mail.transport_of_env ~net ()) with () -> "taken" | exception Invalid_argument why -> why) ]

(* What a visitor writes as an address could go on with commands of its own, for a mail of its own to anybody. *)
let smuggled env =
  let evil = "ada@example.com>\r\nRCPT TO:<bob@example.com" in
  is "a command in an address" (beside env (send ~to_:[ evil ] ())) ~expected:[ {|"RCPT TO:<ada@example.com>\r\nRCPT TO:<bob@example.com>" is no command|}; hello; from; "(hung up)" ];
  let mail = Mail.make ~from:(Mail.Address.v "no-reply@acme.test") ~to_:[ Mail.Address.v evil ] ~subject:"Hi" ~text:"x" () in
  is "is told to who sends it" [ (match Mail.send mail with Ok () -> "sent" | Error why -> Mail.string_of_error why) ]
    ~expected:[ {|invalid message: "ada@example.com>\r\nRCPT TO:<bob@example.com" is no address|} ]

let () =
  Eio_main.run @@ fun env ->
  Mirage_crypto_rng_unix.use_default ();
  let silent = { Eio.Debug.traceln = (fun ?__POS__:_ words -> Format.ikfprintf ignore Format.err_formatter words) } in
  Eio.Fiber.with_binding (Eio.Stdenv.debug env)#traceln silent @@ fun () ->
  List.iter (fun test -> test env) [ one_mail; who_gets_it; a_password; over_tls; all_the_way; smuggled ];
  if !failed then exit 1;
  print_endline "mail/smtp: OK"
