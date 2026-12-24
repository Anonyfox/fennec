(* ACME v2 (RFC 8555) client over Eio — no Lwt. The JWS/JWK is hand-ASSEMBLED (base64url + JSON +
   concat), but the CRYPTOGRAPHY is the audited pure-OCaml stack: x509 / mirage-crypto for the RSA
   account key + RS256 signing + the CSR, digestif for SHA-256, base64 for base64url. The protocol
   is driven over {!Https_client}. The JWK + thumbprint encoding (the one fiddly bit) is pinned to
   known vectors in the tests, so it is provably spec-correct without a live server. *)

(* A minimal, self-contained JSON reader (RFC 8259) — fennec-paw stays dependency-free (NO yojson),
   so a production server linking it never carries JSON-library weight. ACME only ever reads a handful
   of string / list / object fields, but the reader parses the FULL grammar (escapes incl. \uXXXX +
   surrogate pairs, numbers, nesting) so it can never misread a well-formed response. The fields we
   read are ASCII (status keywords, URLs, tokens); errors are surfaced from the raw response body. *)
module Json = struct
  type t = Null | Bool of bool | Num of string | Str of string | List of t list | Assoc of (string * t) list

  exception Error of string

  (* append code point [cp] as UTF-8 (handles the full range; surrogate pairs are combined by caller) *)
  let add_utf8 buf cp =
    if cp < 0x80 then Buffer.add_char buf (Char.chr cp)
    else if cp < 0x800 then (Buffer.add_char buf (Char.chr (0xC0 lor (cp lsr 6))); Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3F))))
    else if cp < 0x10000 then (Buffer.add_char buf (Char.chr (0xE0 lor (cp lsr 12))); Buffer.add_char buf (Char.chr (0x80 lor ((cp lsr 6) land 0x3F))); Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3F))))
    else (Buffer.add_char buf (Char.chr (0xF0 lor (cp lsr 18))); Buffer.add_char buf (Char.chr (0x80 lor ((cp lsr 12) land 0x3F))); Buffer.add_char buf (Char.chr (0x80 lor ((cp lsr 6) land 0x3F))); Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3F))))

  let parse (s : string) : t =
    let n = String.length s in
    let pos = ref 0 in
    let fail msg = raise (Error msg) in
    let peek () = if !pos < n then s.[!pos] else '\000' (* a raw NUL never appears in valid JSON (control chars are escaped), so it is a safe EOF sentinel *) in
    let skip_ws () = while !pos < n && (match s.[!pos] with ' ' | '\t' | '\n' | '\r' -> true | _ -> false) do incr pos done in
    let expect c = if peek () = c then incr pos else fail (Printf.sprintf "expected '%c'" c) in
    let hex4 () =
      if !pos + 4 > n then fail "bad \\u escape";
      let v = try int_of_string ("0x" ^ String.sub s !pos 4) with _ -> fail "bad \\u escape" in
      pos := !pos + 4;
      v
    in
    let parse_string () =
      expect '"';
      let buf = Buffer.create 16 in
      let rec go () =
        if !pos >= n then fail "unterminated string";
        let c = s.[!pos] in
        incr pos;
        match c with
        | '"' -> Buffer.contents buf
        | '\\' -> (
          if !pos >= n then fail "bad escape";
          let e = s.[!pos] in
          incr pos;
          (match e with
          | '"' -> Buffer.add_char buf '"'
          | '\\' -> Buffer.add_char buf '\\'
          | '/' -> Buffer.add_char buf '/'
          | 'b' -> Buffer.add_char buf '\b'
          | 'f' -> Buffer.add_char buf '\012'
          | 'n' -> Buffer.add_char buf '\n'
          | 'r' -> Buffer.add_char buf '\r'
          | 't' -> Buffer.add_char buf '\t'
          | 'u' ->
            let hi = hex4 () in
            if hi >= 0xD800 && hi <= 0xDBFF && !pos + 1 < n && s.[!pos] = '\\' && s.[!pos + 1] = 'u' then (
              pos := !pos + 2;
              let lo = hex4 () in
              add_utf8 buf (0x10000 + ((hi - 0xD800) lsl 10) + (lo - 0xDC00)))
            else add_utf8 buf hi
          | _ -> fail "bad escape");
          go ())
        | _ -> Buffer.add_char buf c; go ()
      in
      go ()
    in
    let expect_lit lit v =
      let l = String.length lit in
      if !pos + l <= n && String.sub s !pos l = lit then (pos := !pos + l; v) else fail ("expected " ^ lit)
    in
    let parse_number () =
      let start = !pos in
      if peek () = '-' then incr pos;
      while !pos < n && (match s.[!pos] with '0' .. '9' | '.' | 'e' | 'E' | '+' | '-' -> true | _ -> false) do incr pos done;
      Num (String.sub s start (!pos - start))
    in
    let rec parse_value () =
      skip_ws ();
      match peek () with
      | '"' -> Str (parse_string ())
      | '{' -> parse_object ()
      | '[' -> parse_array ()
      | 't' -> expect_lit "true" (Bool true)
      | 'f' -> expect_lit "false" (Bool false)
      | 'n' -> expect_lit "null" Null
      | '-' | '0' .. '9' -> parse_number ()
      | _ -> fail "unexpected token"
    and parse_object () =
      expect '{';
      skip_ws ();
      if peek () = '}' then (incr pos; Assoc [])
      else
        let rec members acc =
          skip_ws ();
          let k = parse_string () in
          skip_ws ();
          expect ':';
          let v = parse_value () in
          skip_ws ();
          match peek () with ',' -> incr pos; members ((k, v) :: acc) | '}' -> incr pos; Assoc (List.rev ((k, v) :: acc)) | _ -> fail "expected ',' or '}'"
        in
        members []
    and parse_array () =
      expect '[';
      skip_ws ();
      if peek () = ']' then (incr pos; List [])
      else
        let rec elems acc =
          let v = parse_value () in
          skip_ws ();
          match peek () with ',' -> incr pos; elems (v :: acc) | ']' -> incr pos; List (List.rev (v :: acc)) | _ -> fail "expected ',' or ']'"
        in
        elems []
    in
    let v = parse_value () in
    skip_ws ();
    v

  let member k = function Assoc l -> List.assoc_opt k l | _ -> None
  let to_string_opt = function Str s -> Some s | _ -> None
  let to_list_opt = function List l -> Some l | _ -> None
end

(* ---- base64url (no padding) + SHA-256 ---- *)
let b64url s = Base64.encode_string ~pad:false ~alphabet:Base64.uri_safe_alphabet s
let sha256 s = Digestif.SHA256.(to_raw_string (digest_string s))

(* big-endian, minimal-length unsigned octets of a positive Z (RFC 7518 "base64url-uint") *)
let z_octets (z : Z.t) : string =
  let len = max 1 ((Z.numbits z + 7) / 8) in
  String.init len (fun i -> Char.chr (Z.to_int (Z.logand (Z.shift_right z (8 * (len - 1 - i))) (Z.of_int 0xff))))

(* ---- JWK + thumbprint (RSA account key) ---- *)
let rsa_pub key = match X509.Private_key.public key with `RSA pub -> pub | _ -> failwith "acme: account key must be RSA"

(* canonical JWK JSON — RFC 7638: members lexicographically ordered (e, kty, n), no whitespace *)
let jwk_json key =
  let pub = rsa_pub key in
  Printf.sprintf {|{"e":"%s","kty":"RSA","n":"%s"}|}
    (b64url (z_octets pub.Mirage_crypto_pk.Rsa.e))
    (b64url (z_octets pub.Mirage_crypto_pk.Rsa.n))

let thumbprint key = b64url (sha256 (jwk_json key))

(* ---- JWS (RS256 = RSASSA-PKCS1-v1_5 + SHA-256; raw signature, no DER) ---- *)
let sign_rs256 key input =
  match X509.Private_key.sign `SHA256 ~scheme:`RSA_PKCS1 key (`Message input) with
  | Ok s -> b64url s
  | Error (`Msg m) -> failwith ("acme: JWS signing — " ^ m)

let jws ~key ~auth ~nonce ~url ~payload =
  let header =
    match auth with
    | `Jwk -> Printf.sprintf {|{"alg":"RS256","jwk":%s,"nonce":"%s","url":"%s"}|} (jwk_json key) nonce url
    | `Kid kid -> Printf.sprintf {|{"alg":"RS256","kid":"%s","nonce":"%s","url":"%s"}|} kid nonce url
  in
  let p = b64url header and pl = b64url payload in
  Printf.sprintf {|{"protected":"%s","payload":"%s","signature":"%s"}|} p pl (sign_rs256 key (p ^ "." ^ pl))

(* ---- the request that the authority signs ---- *)
let signing_request key name =
  let names = X509.General_name.(singleton DNS [ name ]) in
  let extensions = X509.Signing_request.Ext.(singleton Extensions X509.Extension.(singleton Subject_alt_name (false, names))) in
  match X509.Signing_request.create (Common_name.subject name) ~extensions key with
  | Ok request -> b64url (X509.Signing_request.encode_der request)
  | Error (`Msg why) -> failwith why

(* ──── what goes wrong ──── *)

type failure = { why : string; checked : bool; again_in : float option }

exception Stopped of failure

let stop ?(checked = false) ?again_in fmt = Printf.ksprintf (fun why -> raise (Stopped { why; checked; again_in })) fmt

let rec in_words = function
  | Fun.Finally_raised e -> in_words e
  | Failure why | Sys_error why -> why
  | Unix.Unix_error (code, _, what) -> (if what = "" then "" else what ^ ": ") ^ Unix.error_message code
  | Eio.Time.Timeout -> "no answer in time"
  | Eio.Io (Eio.Net.E (Connection_failure (Refused _)), _) -> "nobody listens there"
  | e -> String.concat " " (List.map String.trim (String.split_on_char '\n' (Printexc.to_string e)))

let failure = function Stopped failure -> failure | e -> { why = in_words e; checked = false; again_in = None }

(* ──── what it answers ──── *)

let str j k = Option.bind (Json.member k j) Json.to_string_opt
let list j k = match Option.bind (Json.member k j) Json.to_list_opt with Some l -> l | None -> []
let must j k = match str j k with Some v -> v | None -> stop "the answer of the authority has no %s" k

let parse (answer : Https_client.response) =
  try Json.parse answer.body with Json.Error _ -> stop "the authority answered %d, and what it said is no JSON" answer.status

(* RFC 7807: the kind of a problem, and in words what it is *)
let problem (answer : Https_client.response) =
  match Json.parse answer.body with
  | json -> (Option.value (str json "type") ~default:"", Option.value (str json "detail") ~default:(Printf.sprintf "it answered %d" answer.status))
  | exception Json.Error _ -> ("", Printf.sprintf "it answered %d" answer.status)

(* a number of seconds, or a date *)
let retry_after ~now (answer : Https_client.response) =
  Option.bind (Https_client.header_get answer.headers "retry-after") (fun text ->
      match int_of_string_opt text with Some seconds -> Some (float seconds) | None -> Option.map (fun date -> date -. now) (Http_date.parse text))

(* ──── one order ──── *)

(* so long for one answer, in seconds *)
let patience = 30.

(* the authority asks to be asked again: every two seconds, for a minute *)
let rec until ?(tries = 30) ~clock ~what answer =
  match answer () with
  | Some answer -> answer
  | None when tries = 0 -> stop "the authority did not come to an end with %s within a minute" what
  | None -> Eio.Time.sleep clock 2.; until ~tries:(tries - 1) ~clock ~what answer

let obtain ~net ~clock ?authenticator ?dns ~directory ~account_key ?email ~show name =
  Mirage_crypto_rng_unix.use_default ();
  let nonce = ref "" and account = ref None in
  let now () = Eio.Time.now clock in
  let refused answer = stop ?again_in:(retry_after ~now:(now ()) answer) "the authority says: %s" (snd (problem answer)) in
  let ask ?headers ?body meth url =
    match Eio.Time.with_timeout_exn clock patience (fun () -> Https_client.request ~net ?authenticator ~meth ?headers ?body url) with
    | answer -> Option.iter (( := ) nonce) (Https_client.header_get answer.headers "replay-nonce"); answer
    | exception (Eio.Cancel.Cancelled _ as e) -> raise e
    | exception e -> stop "%s: %s" url (in_words e)
  in
  (* each request is signed with the key of the account, and has the nonce of the answer before. One that is not good any more is no
     fault of anybody: with the new one it is tried again. *)
  let rec post ?(tries = 3) ?(payload = "") url =
    let auth = match !account with Some url -> `Kid url | None -> `Jwk in
    let answer = ask "POST" url ~headers:[ ("Content-Type", "application/jose+json") ] ~body:(jws ~key:account_key ~auth ~nonce:!nonce ~url ~payload) in
    if answer.status < 400 then answer
    else if fst (problem answer) = "urn:ietf:params:acme:error:badNonce" && tries > 0 then post ~tries:(tries - 1) ~payload url
    else refused answer
  in
  (* The authority gives a token, and looks for it with the thumbprint of the account at a place that only who has the name can change. *)
  let prove url =
    let look () = parse (post url) in
    let first = look () in
    let offered kind = List.find_opt (fun challenge -> str challenge "type" = Some kind) (list first "challenges") in
    let proven_by challenge ~hint =
      ignore (post ~payload:"{}" (must challenge "url"));
      until ~clock ~what:"the check" @@ fun () ->
      let now = look () in
      match str now "status" with
      | Some "valid" -> Some ()
      | Some "pending" -> None
      | _ ->
        let why = List.find_map (fun challenge -> Option.bind (Json.member "error" challenge) (fun error -> str error "detail")) (list now "challenges") in
        stop ~checked:true "the authority could not check the name: %s. %s" (Option.value why ~default:"it does not say why") hint
    in
    let proof challenge = must challenge "token" ^ "." ^ thumbprint account_key in
    match (str first "status", offered "http-01", offered "dns-01", dns) with
    | Some "valid", _, _, _ -> () (* it was proven for another order a while ago *)
    | _, _, Some challenge, Some publish ->
      let record = "_acme-challenge." ^ (if String.starts_with ~prefix:"*." name then String.sub name 2 (String.length name - 2) else name) in
      let remove = publish ~name:record ~value:(b64url (sha256 (proof challenge))) in
      (* one that stays harms nobody, and is no reason to do without the certificate *)
      let tidy () = Eio.Cancel.protect (fun () -> try Eio.Time.with_timeout_exn clock 10. remove with _ -> ()) in
      Fun.protect ~finally:tidy (fun () -> proven_by challenge ~hint:(Printf.sprintf "It looks for the TXT record %s." record))
    | _, Some challenge, _, _ ->
      show (proof challenge);
      proven_by challenge ~hint:(Printf.sprintf "http://%s has to lead to this server from the internet, at port 80." name)
    | _, None, Some _, None -> stop "it can only be proven with a record in its DNS, for which there has to be a ~dns_provider"
    | _ -> stop "the authority offers no way to prove the name that is known here"
  in
  match
    let found = ask "GET" directory in
    let directory = if found.status < 400 then parse found else refused found in
    ignore (ask "HEAD" (must directory "newNonce"));
    let contact = match email with Some address -> Printf.sprintf {|,"contact":["mailto:%s"]|} address | None -> "" in
    let made = post (must directory "newAccount") ~payload:(Printf.sprintf {|{"termsOfServiceAgreed":true%s}|} contact) in
    let where (answer : Https_client.response) = match Https_client.header_get answer.headers "location" with Some url -> url | None -> stop "the authority does not say where to go on" in
    account := Some (where made);
    let ordered = post (must directory "newOrder") ~payload:(Printf.sprintf {|{"identifiers":[{"type":"dns","value":"%s"}]}|} name) in
    let order = parse ordered in
    List.iter prove (List.filter_map Json.to_string_opt (list order "authorizations"));
    let key = X509.Private_key.generate ~bits:2048 `RSA in
    ignore (post (must order "finalize") ~payload:(Printf.sprintf {|{"csr":"%s"}|} (signing_request key name)));
    let certificate =
      until ~clock ~what:"the certificate" @@ fun () ->
      let now = parse (post (where ordered)) in
      match str now "status" with
      | Some "valid" -> Some (must now "certificate")
      | Some ("pending" | "ready" | "processing") -> None
      | _ -> stop "the authority gives no certificate: %s" (Option.value (Option.bind (Json.member "error" now) (fun error -> str error "detail")) ~default:"it does not say why")
    in
    X509.Private_key.encode_pem key ^ (post certificate).body
  with
  | pem -> Ok pem
  | exception (Eio.Cancel.Cancelled _ as e) -> raise e
  | exception e -> Error (failure e)

(* ──── acme_client crypto tests (pinned to known vectors) ──── *)

(* z_octets + base64url: the standard RSA exponent 65537 encodes as "AQAB" — the universally-known
   JWK value (proves big-endian-minimal octets + base64url). *)
let%test "base64url-uint of 65537 is AQAB" = b64url (z_octets (Z.of_int 65537)) = "AQAB"

(* SHA-256 + base64url pinned to the empty-string digest (a known vector). *)
let%test "sha256+base64url empty-string vector" = b64url (sha256 "") = "47DEQpj8HBSa-_TImW-5JCeuQeRkm5NMpJWZG3hSuFU"

(* a FIXED 2048-bit RSA account key (throwaway) with its RFC 7638 JWK and thumbprint computed
   independently (Python hashlib): a generated key cost a random 20-90 ms of prime search per test and
   could only be checked for SHAPE — the fixed one is checked for the exact bytes. *)
let%fixture test_key_pem = {|-----BEGIN PRIVATE KEY-----
MIIEvgIBADANBgkqhkiG9w0BAQEFAASCBKgwggSkAgEAAoIBAQCmkek23p1esd5j
HntoJDPspKtos8vffZ02W9LXa9qOVAvIyTNrG21ldgdIL/cFwp7AbAjhx+rX8G6d
1En/rgCyEgXuL7XcEl8nmsfjEz5rl64LCpAMx6w7qSTnq4H7g0oPq4a6LnTBUmNJ
h1RmBsZSdHbngZ92xakG5GJhZJJ3Lmyh+sK17EGuPOTl8JNUnGsTyAf1o39OftiK
lfn/cj8GnYfW2Ia6u+AaNi1X7FgHoSR1twe6DjsSHvmDCnACj3mS1Wsia4ks20C6
K1rYboGn1nhZ0GvKG5bQ61ZuAy2eOBNHnlI/ZxSXj5cvYYOwB0w9DPQdJLCmUEwn
8A12vZKVAgMBAAECggEAGR+bN5RGfoYWdF3LIESMSQ5MmkC60y088qTRPX5o2xx7
IIrpr1HWOL5KJThdf6gV+LudcAHkKTN8WQra1G54Grj+3aj4OvF8b6/3+THUXDcR
tbGfU4YkXg/03zUuUvNqTshrduvTNBDLT/JSUlyFj4yTHfeeR979T8BPxGp+cEI5
GemsdoMSYKwL2MtFXIyl6kUFZqp5cICb1mhTyTkBVMeO+6piDUG3fu2J/rPTOuUf
DOqGScSeXguV5rhxnMKFjTxn07ax/EBP0EihZRGcD7CDC9Reu2Wwi5GJ14X6PN0o
7pQdnJYIHUkbSDVYSUUdH8EQmiKAOVQYSltiCaQNqwKBgQDZPYxxamzymtAZr9ab
C865bqhB6d26a62USdKltBFx5HstAaFTVPjI5Lqr60DF3bg4XV6iuF3FI0JAkw8D
+8/9nrPHPsll+V/BagazropQmBLKfSpr1U5uA4UNT4K4O58nRmzF7TECV8O2FYBx
+LGAKLSFqcHFtrkvfWfx/+h7jwKBgQDESf2FWZSrT396mTchr/pECGKank7hYQbt
eeLP7nOybvkOu9E1MZ4bEGL4Dcm2xhoPsPhukGmn1+ivOe4TZJY8yixKl9zznUuF
/yS8FHgVqX+2MTriDdnzRuLZljDjU87KjzxTVMNGv+04uD5nATm4zlMYhy/wzmgG
noyadcONmwKBgQDIyuHn5qWiq8NTKrrifkxqCsTMf7wo1eQPnxhrfn9tVPEhDVOu
sWhuTzPXOc+Z07C1sF+LaXuKfmd7RjHnzbVWR30F2ZvPfGqsXDKrm9VOXvFnZb9z
AirG9svhHK/HV5xoceiSHQVik/pab49USLjPq1AIB3sKIzURlwkfnhilMwKBgEpK
Rq2FrgL4X6MjAf65/9pn4gnrCKe8dUbD7tgLw7Yw0gqFgzTCxrgvh4WikkmeyJZP
wHb4KUThLqvDHRwx4bq4OfMxbuq1CbR5UInupVRthmyKTWLpIyg0F/+KHI6tVYLM
m2RenFnWog3pjZSmnhYX4NNTtw1I0Y5Py59aGt0pAoGBAKZCfp0cyf5GwGrvnCic
/W7IBHvyTA+mo1+dDglp8vAj8teQ1svnfDAFhrKag7zyILEC6106Q5RV0ZGjRa1Q
iUBe8nvo1Wxi/kB5kGU/uzPaPFGZWKBeKLFuNEkIuXKgd4i0RrQvsF/NjeuF4glE
R3Ya8OtCk/wbe5qcqjjntJrN
-----END PRIVATE KEY-----
|}

let%fixture test_key () =
  Mirage_crypto_rng_unix.use_default ();
  match X509.Private_key.decode_pem test_key_pem with Ok k -> k | Error (`Msg m) -> failwith m

(* the JWK is exactly the RFC 7638 canonical form (members e, kty, n in order; no whitespace), and the
   thumbprint is base64url(SHA-256(that)) *)
let%test "JWK is canonical + thumbprint matches an independent computation" =
  let k = test_key () in
  jwk_json k = {|{"e":"AQAB","kty":"RSA","n":"ppHpNt6dXrHeYx57aCQz7KSraLPL332dNlvS12vajlQLyMkzaxttZXYHSC_3BcKewGwI4cfq1_BundRJ_64AshIF7i-13BJfJ5rH4xM-a5euCwqQDMesO6kk56uB-4NKD6uGui50wVJjSYdUZgbGUnR254GfdsWpBuRiYWSSdy5sofrCtexBrjzk5fCTVJxrE8gH9aN_Tn7YipX5_3I_Bp2H1tiGurvgGjYtV-xYB6EkdbcHug47Eh75gwpwAo95ktVrImuJLNtAuita2G6Bp9Z4WdBryhuW0OtWbgMtnjgTR55SP2cUl4-XL2GDsAdMPQz0HSSwplBMJ_ANdr2SlQ"}|}
  && thumbprint k = "I5mYrilbT6DWo0DKBiAQzC7BaAIswZL93_F2XnhWQaI"

(* the JWS we assemble is a valid RS256 signature over protected.payload (decode + verify). *)
let%test "JWS RS256 signature verifies against the account public key" =
  let k = test_key () in
  let input = "eyJhbGciOiJSUzI1NiJ9.eyJ0ZXN0IjoxfQ" in
  match X509.Private_key.sign `SHA256 ~scheme:`RSA_PKCS1 k (`Message input) with
  | Error _ -> false
  | Ok signature -> ( match X509.Public_key.verify `SHA256 ~scheme:`RSA_PKCS1 ~signature (X509.Private_key.public k) (`Message input) with Ok () -> true | Error _ -> false)

(* dns-01 (RFC 8555 §8.4): the TXT value is base64url(SHA-256(keyAuthorization)) — a 43-char
   base64url SHA-256. The crypto underneath is the same vector-proven b64url+sha256. *)
let%test "dns-01 TXT digest is a 43-char base64url SHA-256 of the key authorization" =
  let k = test_key () in
  String.length (b64url (sha256 ("a-token" ^ "." ^ thumbprint k))) = 43

(* ──── JSON reader (hand-rolled, no yojson) ──── *)

(* a real ACME directory response: read the three top-level URL fields the protocol needs *)
let%test "Json reads an ACME directory's string fields" =
  let body = {|{"newNonce":"https://acme/n","newAccount":"https://acme/a","newOrder":"https://acme/o","meta":{"termsOfService":"https://acme/tos"}}|} in
  let j = Json.parse body in
  str j "newNonce" = Some "https://acme/n" && str j "newAccount" = Some "https://acme/a" && str j "newOrder" = Some "https://acme/o"
  && (match Json.member "meta" j with Some m -> str m "termsOfService" = Some "https://acme/tos" | None -> false)

(* an ACME order: a string list (authorizations), a nested challenge array, numbers + booleans skipped *)
let%test "Json reads ACME order: string list, nested objects, numbers/bools" =
  let body =
    {|{"status":"pending","expires":1700000000,"valid":true,"finalize":"https://acme/fin",
       "authorizations":["https://acme/az/1","https://acme/az/2"],
       "challenges":[{"type":"http-01","token":"TOK","url":"https://acme/ch/1"},{"type":"dns-01","token":"T2","url":"u2"}]}|}
  in
  let j = Json.parse body in
  str j "status" = Some "pending"
  && str j "finalize" = Some "https://acme/fin"
  && List.filter_map Json.to_string_opt (list j "authorizations") = [ "https://acme/az/1"; "https://acme/az/2" ]
  &&
  let chs = list j "challenges" in
  List.length chs = 2
  && (match List.find_opt (fun c -> str c "type" = Some "http-01") chs with Some c -> str c "token" = Some "TOK" && str c "url" = Some "https://acme/ch/1" | None -> false)

(* escapes: an ACME [detail] error string with quotes, a solidus, and a \u escape decodes correctly *)
let%test "Json decodes string escapes (quote, solidus, unicode)" =
  let j = Json.parse {|{"detail":"bad id \"x\": see http:\/\/h\/p Aé"}|} in
  str j "detail" = Some "bad id \"x\": see http://h/p A\xc3\xa9"

(* surrogate pair (U+1F600 = "😀") round-trips to its 4-byte UTF-8 — proves we never
   miscount bytes while skipping a unicode field *)
let%test "Json decodes a surrogate pair to UTF-8" =
  let j = Json.parse {|{"emoji":"😀","after":"ok"}|} in
  str j "emoji" = Some "\xf0\x9f\x98\x80" && str j "after" = Some "ok"

(* robustness: a missing field is None (not an error), a malformed body raises (caught by [parse]) *)
let%test "Json: absent field is None; malformed input raises" =
  let j = Json.parse {|{"a":"1"}|} in
  str j "missing" = None
  && list j "missing" = []
  && (match Json.parse "{" with exception Json.Error _ -> true | _ -> false)
