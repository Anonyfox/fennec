(* One mail, one connection (RFC 5321). *)

module Dial = Paw.Dial
module Ip = Paw.Ip

type security = Plaintext | Starttls | Implicit_tls

type config = {
  host : string;
  port : int;
  security : security;
  user : string option;
  pass : string option;
  ehlo_domain : string;
}

(* A server may look for spam before it takes a mail, and says nothing meanwhile: Postfix gives its filters 100 seconds. Who gives up
   earlier sends the mail again, although it has been taken. *)
let patience = 120.
let most_said = 64 * 1024

type talk = { server : Dial.t; heard : Eio.Buf_read.t }

let over server = { server; heard = Eio.Buf_read.of_flow ~max_size:most_said (Dial.flow server) }

(* the number of an answer, and its words: "250-SIZE", "250-STARTTLS" and "250 OK" are one *)
let answer { server; heard } =
  let said = Buffer.create 128 in
  let rec go () =
    let line = try Eio.Buf_read.line heard with Eio.Buf_read.Buffer_limit_exceeded -> Dial.fail server "says more than %d KB at once" (most_said / 1024) in
    if Buffer.length said + String.length line > most_said then Dial.fail server "says more than %d KB at once" (most_said / 1024);
    Buffer.add_string said (Mail_words.line line);
    if String.length line > 3 && line.[3] = '-' then (Buffer.add_char said ' '; go ())
    else
      match int_of_string_opt (String.sub line 0 (min 3 (String.length line))) with
      | Some code when code >= 200 -> (code, Buffer.contents said)
      | _ -> Dial.fail server "speaks no SMTP here: it says %S" (String.sub line 0 (min 40 (String.length line)))
  in
  go ()

let write { server; _ } text = Eio.Flow.copy_string text (Dial.flow server)

(* a line break would begin a command of its own *)
let line talk text =
  if String.exists (fun c -> c = '\r' || c = '\n') text then failwith (Printf.sprintf "%S is no command" text);
  write talk (text ^ "\r\n")

(* [what] is what the log may show of it *)
let expect talk ~what wanted =
  let code, said = answer talk in
  if code / 100 <> wanted then Dial.fail talk.server "answers %s with: %s" what said;
  said

let ask talk ?what wanted text = line talk text; expect talk ~what:(Option.value what ~default:text) wanted

let contains hay sub =
  let hl = String.length hay and sl = String.length sub in
  let rec go i = i + sl <= hl && (String.sub hay i sl = sub || go (i + 1)) in
  go 0

(* RFC 5321 §4.5.2 transparency: a leading '.' on ANY line is doubled, so a body line that happens to be
   "." cannot be read as the end-of-data marker *)
let dot_stuff data =
  let b = Buffer.create (String.length data + 16) in
  String.iteri
    (fun i c ->
      if c = '.' && (i = 0 || data.[i - 1] = '\n') then Buffer.add_char b '.';
      Buffer.add_char b c)
    data;
  Buffer.contents b

(* on this machine, or in a network of its own with it: no address of these is on the internet *)
let here = Ip.within (List.map Ip.range [ "127.0.0.0/8"; "::1" ])
let near = Ip.within (List.map Ip.range [ "10.0.0.0/8"; "172.16.0.0/12"; "192.168.0.0/16"; "100.64.0.0/10"; "169.254.0.0/16"; "fc00::/7"; "fe80::/10" ])

let sign_in talk ~offers user pass =
  let what = "the password" and encoded = Base64.encode_string in
  if contains offers "AUTH" && contains offers "PLAIN" then ignore (ask talk ~what 2 ("AUTH PLAIN " ^ encoded ("\000" ^ user ^ "\000" ^ pass)))
  else if contains offers "AUTH" && contains offers "LOGIN" then begin
    ignore (ask talk 3 "AUTH LOGIN");
    ignore (ask talk ~what 3 (encoded user));
    ignore (ask talk ~what 2 (encoded pass))
  end
  else Dial.fail talk.server "takes no password, neither with AUTH PLAIN nor with AUTH LOGIN: a MAIL_URL for it has none"

let who_and_why refused = String.concat "; " (List.map (fun (who, (_, why)) -> who ^ ": " ^ why) refused)

(* what comes back is who does not get it, with the answer of the server *)
let converse ?authenticator config ~envelope_from ~recipients ~data server =
  let hello talk = String.uppercase_ascii (ask talk 2 ("EHLO " ^ config.ehlo_domain)) in
  let address = Dial.address server in
  let secure () = Dial.secure ?authenticator server in
  let talk = over (if config.security = Implicit_tls then secure () else server) in
  ignore (expect talk ~what:"the call" 2);
  let offers = hello talk in
  (* on this machine a certificate would mostly be one that nobody has signed, and there is nobody to hide from *)
  let starts_tls = config.security = Starttls && contains offers "STARTTLS" && not (here address) in
  let talk, offers =
    if not starts_tls then (talk, offers)
    else begin
      ignore (ask talk 2 "STARTTLS");
      let talk = over (secure ()) in
      (talk, hello talk)
    end
  in
  (match (config.user, config.pass) with
  | Some user, Some pass ->
    (* whoever is in between can take the offer of TLS away, and read on *)
    if config.security = Starttls && not (starts_tls || here address || near address) then
      Dial.fail server "offers no TLS, and the password is not sent to it in plain text: smtps:// is for a server that has TLS from the start";
    sign_in talk ~offers user pass
  | _ -> ());
  let other_letters = List.exists (String.exists (fun c -> c > '~')) (envelope_from :: recipients) in
  ignore (ask talk 2 (Printf.sprintf "MAIL FROM:<%s>%s" envelope_from (if other_letters && contains offers "SMTPUTF8" then " SMTPUTF8" else "")));
  let answers = List.map (fun who -> line talk (Printf.sprintf "RCPT TO:<%s>" who); (who, answer talk)) recipients in
  let taken, refused = List.partition (fun (_, (code, _)) -> code / 100 = 2) answers in
  if taken = [] then Dial.fail server "takes no mail for %s" (if refused = [] then "nobody" else who_and_why refused);
  ignore (ask talk 3 "DATA");
  write talk (dot_stuff (if String.ends_with ~suffix:"\r\n" data then data else data ^ "\r\n") ^ ".\r\n");
  ignore (expect talk ~what:"the mail" 2);
  (* it has the mail now, whatever comes *)
  Eio.Fiber.first
    (fun () -> try ignore (ask talk 2 "QUIT") with Eio.Cancel.Cancelled _ as e -> raise e | _ -> ())
    (fun () -> Eio_unix.sleep 1.);
  refused

let rec send ~net ?authenticator config ~envelope_from ~recipients ~data =
  match Dial.connect ~net ~patience ~host:config.host ~port:config.port (converse ?authenticator config ~envelope_from ~recipients ~data) with
  | exception Failure why -> Error why
  | refused ->
    (* It may take only so many at once (452), so these are tried once more. But some have the mail now, and must not get it twice:
       whatever comes, it has not failed as a whole any more. *)
    let later, never = List.partition (fun (_, (code, _)) -> code / 100 = 4) refused in
    let still = if later = [] then Ok () else send ~net ?authenticator config ~envelope_from ~recipients:(List.map fst later) ~data in
    let without = (if never = [] then [] else [ who_and_why never ]) @ match still with Ok () -> [] | Error why -> [ why ] in
    if without <> [] then Printf.eprintf "fennec: mail: %s:%d has taken a mail, but not for everybody: %s\n%!" config.host config.port (String.concat "; " without);
    Ok ()
