module A = Mail_address

type attachment = { filename : string; content_type : string; content : string }

let crlf = "\r\n"

(* base64, wrapped at 76 columns per line (the MIME line-length limit) *)
let b64 s =
  let e = Base64.encode_string s in
  let n = String.length e in
  let buf = Buffer.create (n + (n / 76 * 2) + 8) in
  let rec go i =
    if i >= n then ()
    else (
      let k = min 76 (n - i) in
      Buffer.add_substring buf e i k;
      Buffer.add_string buf crlf;
      go (i + k))
  in
  go 0;
  Buffer.contents buf

(* RFC 5322 date, always emitted in UTC (+0000) *)
let months = [| "Jan"; "Feb"; "Mar"; "Apr"; "May"; "Jun"; "Jul"; "Aug"; "Sep"; "Oct"; "Nov"; "Dec" |]
let wdays = [| "Sun"; "Mon"; "Tue"; "Wed"; "Thu"; "Fri"; "Sat" |]

let date_header now =
  let tm = Unix.gmtime now in
  Printf.sprintf "%s, %02d %s %04d %02d:%02d:%02d +0000" wdays.(tm.Unix.tm_wday) tm.Unix.tm_mday
    months.(tm.Unix.tm_mon) (tm.Unix.tm_year + 1900) tm.Unix.tm_hour tm.Unix.tm_min tm.Unix.tm_sec

(* a unique-enough Message-ID — uniqueness, not unpredictability, so no CSPRNG needed *)
let seq = Atomic.make 0

let message_id domain =
  Printf.sprintf "<%.0f.%d.%d@%s>" (Unix.gettimeofday () *. 1e6) (Unix.getpid ()) (Atomic.fetch_and_add seq 1)
    (Mail_words.line domain)

let domain_of (a : A.t) =
  match String.index_opt a.A.email '@' with
  | Some i -> String.sub a.A.email (i + 1) (String.length a.A.email - i - 1)
  | None -> "localhost"

let same a b = String.lowercase_ascii a = String.lowercase_ascii b
let with_id ~from headers = if List.exists (fun (name, _) -> same name "Message-ID") headers then headers else ("Message-ID", message_id (domain_of from)) :: headers

(* ---- MIME entity model: a part is its headers + an already-encoded body, rendered uniformly ---- *)

type entity = { headers : (string * string) list; body : string }

let render { headers; body } = String.concat "" (List.map (fun (k, v) -> k ^ ": " ^ v ^ crlf) headers) ^ crlf ^ body

let leaf ~content_type ?disposition body =
  { headers =
      [ ("Content-Type", content_type); ("Content-Transfer-Encoding", "base64") ]
      @ (match disposition with Some d -> [ ("Content-Disposition", d) ] | None -> []);
    body = b64 body
  }

let text_entity t = leaf ~content_type:"text/plain; charset=UTF-8" t
let html_entity h = leaf ~content_type:"text/html; charset=UTF-8" h

(* a name with other than plain letters is there twice: for who does not know RFC 2231, and as it is *)
let attach_entity (a : attachment) =
  let plain = String.map (fun c -> if c < ' ' || c > '~' || c = '"' || c = '\\' then '_' else c) a.filename in
  let whole = if plain = a.filename then "" else ";\r\n filename*=UTF-8''" ^ Paw.Http.percent_encode a.filename in
  leaf
    ~content_type:(Printf.sprintf "%s;\r\n name=\"%s\"" (Mail_words.line a.content_type) plain)
    ~disposition:(Printf.sprintf "attachment;\r\n filename=\"%s\"%s" plain whole)
    a.content

let bnd = Atomic.make 0

let multipart subtype (parts : entity list) =
  let b = Printf.sprintf "=_fennec_%s_%d_%.0f=" subtype (Atomic.fetch_and_add bnd 1) (Unix.gettimeofday ()) in
  let body = String.concat "" (List.map (fun p -> "--" ^ b ^ crlf ^ render p ^ crlf) parts) ^ "--" ^ b ^ "--" ^ crlf in
  { headers = [ ("Content-Type", Printf.sprintf "multipart/%s; boundary=\"%s\"" subtype b) ]; body }

(* the body entity for the text/html content, before any attachment wrapping *)
let body_core text html =
  match (text, html) with
  | Some t, Some h -> multipart "alternative" [ text_entity t; html_entity h ]
  | None, Some h -> html_entity h
  | Some t, None -> text_entity t
  | None, None -> text_entity "" (* serialize's callers guarantee a body; this is a defensive default *)

let serialize ~from ~to_ ~cc ?reply_to ~subject ?text ?html ?(headers = []) ?(attachments = []) () =
  let core = body_core text html in
  let body_entity = match attachments with [] -> core | atts -> multipart "mixed" (core :: List.map attach_entity atts) in
  let ours =
    [ ("Date", date_header (Unix.gettimeofday ())); ("From", A.to_header from); ("To", A.header_list to_) ]
    @ (match cc with [] -> [] | _ -> [ ("Cc", A.header_list cc) ])
    @ (match reply_to with Some r -> [ ("Reply-To", A.to_header r) ] | None -> [])
    @ [ ("Subject", Mail_words.text subject) ]
  in
  let named name = String.map (fun c -> if c <= ' ' || c > '~' || c = ':' then '-' else c) name in
  let theirs = List.map (fun (name, value) -> (named name, Mail_words.text value)) (with_id ~from headers) in
  (* each may be there once: a mail with two of them is refused by some *)
  let without others = List.filter (fun (name, _) -> not (List.exists (fun (other, _) -> same name other) others)) in
  (* the body entity's own Content-Type / Transfer-Encoding live at the top level of the message *)
  let about_the_body = ("MIME-Version", "1.0") :: body_entity.headers in
  render { headers = without theirs ours @ without about_the_body theirs @ about_the_body; body = body_entity.body }

(* the names of all headers, those of the parts too: nothing else in a mail has a line with a colon in it *)
let%fixture names_ mail =
  String.split_on_char '\n' (String.map (fun c -> if c = '\r' then '\n' else c) mail)
  |> List.filter_map (fun line -> if String.starts_with ~prefix:" " line then None else Option.map (String.sub line 0) (String.index_opt line ':'))

let%test_unit "no text brings a header of its own" =
  let mail ?(subject = "Hi") ?(name = "Ada") ?(email = "ada@example.com") ?(value = "1") ?(file = "r.pdf") ?(kind = "application/pdf") () =
    serialize ~from:(A.v ~name email) ~to_:[ A.v ~name email ] ~cc:[] ~reply_to:(A.v ~name email) ~subject ~text:"x" ~headers:[ ("X-Id", value) ]
      ~attachments:[ { filename = file; content_type = kind; content = "x" } ]
      ()
  in
  List.iter
    (fun evil ->
      let harmless what mail_with = Hunt_unit.check_eq (Printf.sprintf "%s: %S" what evil) ~show:(String.concat " ") ~expected:(names_ (mail ())) ~got:(names_ mail_with) in
      harmless "subject" (mail ~subject:evil ());
      harmless "name" (mail ~name:evil ());
      harmless "address" (mail ~email:evil ());
      harmless "header" (mail ~value:evil ());
      harmless "name of a file" (mail ~file:evil ());
      harmless "kind of a file" (mail ~kind:evil ()))
    [ "a\r\nX-Evil: 1"; "a\nX-Evil: 1"; "a\rX-Evil: 1"; "\"\r\n\r\nX-Evil: 1"; "é\r\nX-Evil: 1" ]

let%fixture contains hay sub =
  let hl = String.length hay and sl = String.length sub in
  let rec go i = i + sl <= hl && (String.sub hay i sl = sub || go (i + 1)) in
  sl = 0 || go 0

let%fixture ada () = A.v ~name:"Ada" "ada@example.com"

let%test_unit "no line is longer than a mail may have" =
  let many = List.init 200 (fun i -> A.v ~name:(Printf.sprintf "Somebody %d" i) (Printf.sprintf "somebody.%d@example.com" i)) in
  let mail =
    serialize ~from:(ada ()) ~to_:many ~cc:many ~subject:(String.make 3000 'x') ~text:(String.make 3000 'x') ~headers:[ ("X-Long", String.make 3000 'x') ]
      ~attachments:[ { filename = String.concat "" (List.init 127 (fun _ -> "é")); content_type = "text/plain"; content = "x" } ]
      ()
  in
  let longest = List.fold_left (fun most line -> max most (String.length line)) 0 (String.split_on_char '\n' mail) in
  Hunt_unit.check (Printf.sprintf "the longest line has %d letters" longest) (longest <= 998)

let%fixture bob () = A.v "bob@example.com"

let%test "text+html becomes multipart/alternative with both parts base64-encoded" =
  let m = serialize ~from:(ada ()) ~to_:[ (bob ()) ] ~cc:[] ~subject:"Hi" ~text:"plain" ~html:"<b>rich</b>" () in
  contains m "Content-Type: multipart/alternative;"
  && contains m "Content-Type: text/plain; charset=UTF-8"
  && contains m "Content-Type: text/html; charset=UTF-8"
  && contains m (Base64.encode_string "plain")
  && contains m (Base64.encode_string "<b>rich</b>")
  && contains m "\r\n" (* CRLF line endings *)

let%test "html-only is a single text/html part (no multipart)" =
  let m = serialize ~from:(ada ()) ~to_:[ (bob ()) ] ~cc:[] ~subject:"Hi" ~html:"<p>x</p>" () in
  contains m "Content-Type: text/html; charset=UTF-8" && not (contains m "multipart/")

let%test "attachments wrap the body in multipart/mixed with a filename disposition" =
  let m =
    serialize ~from:(ada ()) ~to_:[ (bob ()) ] ~cc:[] ~subject:"Hi" ~text:"hi"
      ~attachments:[ { filename = "r.pdf"; content_type = "application/pdf"; content = "%PDF" } ]
      ()
  in
  contains m "Content-Type: multipart/mixed;"
  && contains m "Content-Disposition: attachment;\r\n filename=\"r.pdf\"\r\n"
  && contains m (Base64.encode_string "%PDF")

let%test "required headers are present; a non-ASCII subject is RFC-2047 encoded; Cc only when given" =
  let m = serialize ~from:(ada ()) ~to_:[ (bob ()) ] ~cc:[ (ada ()) ] ~subject:"Café" ~text:"x" () in
  contains m "From: Ada <ada@example.com>"
  && contains m "To: bob@example.com"
  && contains m "Cc: Ada <ada@example.com>"
  && contains m "MIME-Version: 1.0"
  && contains m "Message-ID: <"
  && contains m ("Subject: =?UTF-8?B?" ^ Base64.encode_string "Café" ^ "?=")
  && not (contains (serialize ~from:(ada ()) ~to_:[ (bob ()) ] ~cc:[] ~subject:"s" ~text:"x" ()) "Cc:")

let%test_unit "a header of the program's own takes the place of ours" =
  let mail = serialize ~from:(ada ()) ~to_:[ (bob ()) ] ~cc:[] ~subject:"Hi" ~text:"x" ~headers:[ ("Message-Id", "<7@x>"); ("In-Reply-To", "<6@x>"); ("content-type", "text/x") ] () in
  let is_there once line = Hunt_unit.check line (List.length (List.filter (( = ) (line ^ "\r")) (String.split_on_char '\n' mail)) = once) in
  is_there 1 "Message-Id: <7@x>";
  is_there 1 "In-Reply-To: <6@x>";
  is_there 1 "Content-Type: text/plain; charset=UTF-8";
  Hunt_unit.check "nothing else" (not (contains mail "Message-ID:" || contains mail "content-type:"))
