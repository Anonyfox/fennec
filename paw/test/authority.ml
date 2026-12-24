(* An authority for certificates that is made up: as much of ACME (RFC 8555) as an order needs, all of it on this machine. It checks
   each signature, gives a token for a name, looks for it at the server that should have the name, and signs. *)

type order = { id : int; name : string; token : string; mutable proven : (unit, string) result option; mutable certificate : string }
type account = { key : X509.Public_key.t; thumbprint : string }

type t = {
  net : [ `Generic | `Unix ] Eio.Net.ty Eio.Resource.t;
  port : int;  (* where it is *)
  mutable looks_at : int;  (* the port of the servers of all names *)
  mutable check : string -> (unit, string) result;  (* before it looks *)
  records : (string, string) Hashtbl.t;  (* the TXT records of all names *)
  mutable stale : int;  (* so many good nonces are refused *)
  mutable orders : order list;
  accounts : (string, account) Hashtbl.t;
  nonces : (string, unit) Hashtbl.t;
  key : X509.Private_key.t;
  itself : X509.Certificate.t;  (* who trusts this trusts what it signs *)
}

let ok = function Ok it -> it | Error (`Msg why) -> failwith why
let url t path = Printf.sprintf "http://127.0.0.1:%d%s" t.port path
let directory t = url t "/directory"
let ordered t = List.sort compare (List.map (fun order -> order.name) t.orders)

(* ──── certificates ──── *)

let made_up = [ X509.Distinguished_name.(Relative_distinguished_name.singleton (CN (Common_name.v "A made-up authority"))) ]
let in_days days = Option.get (Ptime.of_float_s (Float.round (Unix.time () +. (days *. 86400.))))
let sign key request extensions = Result.get_ok (X509.Signing_request.sign request ~valid_from:(in_days (-1.)) ~valid_until:(in_days 90.) ~extensions key made_up)

let make ~net ~port =
  Mirage_crypto_rng_unix.use_default ();
  let key = X509.Private_key.generate `P256 in
  let itself = sign key (ok (X509.Signing_request.create made_up key)) X509.Extension.(singleton Basic_constraints (true, (true, None))) in
  {
    net = (net :> [ `Generic | `Unix ] Eio.Net.ty Eio.Resource.t); port; looks_at = 0; check = (fun _ -> Ok ()); records = Hashtbl.create 4; stale = 0; orders = [];
    accounts = Hashtbl.create 4; nonces = Hashtbl.create 64; key; itself;
  }

let certificate t name request =
  let names = X509.General_name.(singleton DNS [ name ]) in
  X509.Certificate.encode_pem (sign t.key (ok (X509.Signing_request.decode_der request)) X509.Extension.(singleton Subject_alt_name (false, names)))

(* ──── what it is told ──── *)

(* the text of this name in some JSON: none here has a quote in it *)
let find name json =
  let mark = Printf.sprintf "%S:\"" name in
  let size = String.length mark in
  let rec from at =
    if at + size > String.length json then None
    else if String.sub json at size = mark then Some (String.sub json (at + size) (String.index_from json (at + size) '"' - at - size))
    else from (at + 1)
  in
  from 0

let text name json = match find name json with Some text -> text | None -> failwith (Printf.sprintf "no %s in %s" name json)
let of_base64 = Base64.decode_exn ~pad:false ~alphabet:Base64.uri_safe_alphabet
let to_base64 = Base64.encode_string ~pad:false ~alphabet:Base64.uri_safe_alphabet
let sha256 text = to_base64 Digestif.SHA256.(to_raw_string (digest_string text))

(* a new account has its key in the header *)
let account_of header =
  let number name = let bytes = of_base64 (text name header) in Z.of_bits (String.init (String.length bytes) (fun i -> bytes.[String.length bytes - 1 - i])) in
  let as_one = Printf.sprintf {|{"e":"%s","kty":"RSA","n":"%s"}|} (text "e" header) (text "n" header) in
  { key = `RSA (ok (Mirage_crypto_pk.Rsa.pub ~e:(number "e") ~n:(number "n"))); thumbprint = sha256 as_one }

(* ──── what it answers ──── *)

let answer t ?status ?(headers = []) c body =
  let nonce = Printf.sprintf "nonce-%d-%d" (Hashtbl.length t.nonces) (Random.bits ()) in
  Hashtbl.replace t.nonces nonce ();
  Paw.Conn.json c ?status ~headers:(("Replay-Nonce", nonce) :: headers) body

let refuse t c kind detail = answer t ~status:400 c (Printf.sprintf {|{"type":"urn:ietf:params:acme:error:%s","detail":"%s"}|} kind detail)

(* What is asked has to be signed by the account, for this address, with a nonce that was given and not yet used. *)
let signed t f c =
  let body = (Paw.Conn.req c).body in
  let part = text "protected" body and payload = text "payload" body in
  let header = of_base64 part in
  let account = match find "kid" header with Some account -> Hashtbl.find t.accounts account | None -> account_of header in
  let proven = X509.Public_key.verify `SHA256 ~scheme:`RSA_PKCS1 ~signature:(of_base64 (text "signature" body)) account.key (`Message (part ^ "." ^ payload)) in
  let nonce = text "nonce" header in
  let known = Hashtbl.mem t.nonces nonce in
  Hashtbl.replace t.nonces nonce ();
  Hashtbl.remove t.nonces nonce;
  if Result.is_error proven || text "url" header <> url t (Paw.Conn.path c) then refuse t c "malformed" "the signature is not right"
  else if (not known) || t.stale > 0 then (t.stale <- t.stale - 1; refuse t c "badNonce" "this nonce is not good any more")
  else f account (of_base64 payload) c

(* what the server shows for this token when it is asked for the name *)
let shown t order =
  Eio.Switch.run @@ fun sw ->
  match Eio.Net.connect ~sw t.net (`Tcp (Eio.Net.Ipaddr.V4.loopback, t.looks_at)) with
  | exception Eio.Io (Eio.Net.E (Connection_failure _), _) -> Error "Connection refused"
  | flow -> (
    Eio.Flow.copy_string (Printf.sprintf "GET /.well-known/acme-challenge/%s HTTP/1.1\r\nHost: %s\r\nConnection: close\r\n\r\n" order.token order.name) flow;
    let lines = List.map String.trim (String.split_on_char '\n' (Eio.Flow.read_all flow)) in
    match String.split_on_char ' ' (List.hd lines) with _ :: "200" :: _ -> Ok (List.nth lines (List.length lines - 1)) | _ -> Error (List.hd lines))

let below name = if String.starts_with ~prefix:"*." name then String.sub name 2 (String.length name - 2) else name

let look t order account ~kind =
  let proof = order.token ^ "." ^ account.thumbprint in
  let found, wanted =
    if kind = "dns-01" then (Option.to_result ~none:"no TXT record" (Hashtbl.find_opt t.records ("_acme-challenge." ^ below order.name)), sha256 proof)
    else (Result.bind (t.check order.name) (fun () -> shown t order), proof)
  in
  Result.bind found (fun found -> if found = wanted then Ok () else Error (Printf.sprintf "it shows %s" found))

let endpoint t =
  let post path f endpoint = Paw.post path (signed t f) endpoint in
  let about path f = post path (fun account payload c -> let id = int_of_string (Option.get (Paw.Conn.path_param c "id")) in f account payload (List.find (fun order -> order.id = id) t.orders) c) in
  let at what order = url t (Printf.sprintf "/%s/%d" what order.id) in
  let status order =
    let status = if order.certificate <> "" then "valid" else match order.proven with Some (Ok ()) -> "ready" | Some (Error _) -> "invalid" | None -> "pending" in
    Printf.sprintf {|{"status":"%s","finalize":"%s","authorizations":["%s"],"certificate":"%s"}|} status (at "finalize" order) (at "authorization" order) (at "certificate" order)
  in
  Paw.endpoint ~name:"authority" ()
  |> Paw.get "/directory" (fun c ->
         answer t c (Printf.sprintf {|{"newNonce":"%s","newAccount":"%s","newOrder":"%s"}|} (url t "/nonce") (url t "/account") (url t "/order")))
  |> Paw.get "/nonce" (fun c -> answer t c "")
  |> post "/account" (fun account _ c ->
         let its = url t ("/account/" ^ account.thumbprint) in
         Hashtbl.replace t.accounts its account;
         answer t ~status:201 ~headers:[ ("Location", its) ] c {|{"status":"valid"}|})
  |> post "/order" (fun _ payload c ->
         let id = List.length t.orders + 1 in
         let order = { id; name = text "value" payload; token = Printf.sprintf "token-%d-%d" id (Random.bits ()); proven = None; certificate = "" } in
         t.orders <- order :: t.orders;
         answer t ~status:201 ~headers:[ ("Location", at "order" order) ] c (status order))
  |> about "/order/:id" (fun _ _ order c -> answer t c (status order))
  |> about "/authorization/:id" (fun _ _ order c ->
         let status, why = match order.proven with None -> ("pending", "") | Some (Ok ()) -> ("valid", "") | Some (Error why) -> ("invalid", Printf.sprintf {|,"error":{"detail":"%s"}|} why) in
         let challenge kind = Printf.sprintf {|{"type":"%s","token":"%s","url":"%s/%s"%s}|} kind order.token (at "challenge" order) kind why in
         let kinds = if String.starts_with ~prefix:"*" order.name then [ "dns-01" ] else [ "tls-alpn-01"; "http-01"; "dns-01" ] in
         answer t c (Printf.sprintf {|{"status":"%s","challenges":[%s]}|} status (String.concat "," (List.map challenge kinds))))
  |> about "/challenge/:id/:kind" (fun account _ order c ->
         order.proven <- Some (look t order account ~kind:(Option.get (Paw.Conn.path_param c "kind")));
         answer t c {|{"status":"processing"}|})
  |> about "/finalize/:id" (fun _ payload order c ->
         if order.proven = Some (Ok ()) then (order.certificate <- certificate t order.name (of_base64 (text "csr" payload)); answer t c (status order))
         else refuse t c "orderNotReady" "the name is not proven")
  |> about "/certificate/:id" (fun _ _ order c -> answer t c order.certificate)
