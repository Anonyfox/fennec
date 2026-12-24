module Challenge = Accounts_challenge
module Identity = Accounts_identity
module Bson = Bson

type address = string
type t = { challenge : Challenge.t }

type error =
  | Invalid_email of string
  | Invalid_token
  | Email_mismatch
  | Otp_mismatch
  | Invalid_otp_code
  | Invalid_otp_config of string
  | Challenge_error of Challenge.error
  | Identity_error of Identity.error

let string_of_error = function
  | Invalid_email email -> "Invalid email address: " ^ email
  | Invalid_token -> "Invalid email challenge token"
  | Email_mismatch -> "Email challenge was issued for a different address"
  | Otp_mismatch -> "Incorrect email code"
  | Invalid_otp_code -> "Invalid email code"
  | Invalid_otp_config s -> s
  | Challenge_error e -> Challenge.string_of_error e
  | Identity_error e -> Identity.string_of_error e

let make ~challenge = { challenge }

let normalize raw =
  match Identity.email ~verified:false raw with Ok key -> Ok (Identity.subject key) | Error _ -> Error (Invalid_email raw)

let address_to_string a = a

let identity ~verified address =
  match Identity.email ~verified address with Ok key -> Ok key | Error e -> Error (Identity_error e)

type binding = {
  email : address;
  user_id : string option;
  org_id : string option;
  connection_id : string option;
  redirect : string option;
}

let binding ?user_id ?org_id ?connection_id ?redirect email =
  { email; user_id; org_id; connection_id; redirect }

let metadata ?(data = []) b : Challenge.metadata =
  {
    email = Some b.email;
    user_id = b.user_id;
    org_id = b.org_id;
    connection_id = b.connection_id;
    redirect = b.redirect;
    data;
  }

type issued = {
  token : Challenge.token;
  record : Challenge.record;
  binding : binding;
}

let issue t purpose ?ttl b =
  match Challenge.create t.challenge ~purpose ~metadata:(metadata b) ?ttl () with
  | Ok issued -> Ok { token = issued.token; record = issued.record; binding = b }
  | Error e -> Error (Challenge_error e)

let issue_verification t ?ttl b = issue t Challenge.Email_verification ?ttl b
let issue_login_link t ?ttl b = issue t Challenge.Email_login ?ttl b

let token_id token =
  let raw = Challenge.token_to_string token in
  match String.index_opt raw '.' with
  | None -> Error Invalid_token
  | Some 0 -> Error Invalid_token
  | Some i -> Ok (String.sub raw 0 i)

let precheck_email t ?expected token =
  match expected with
  | None -> Ok ()
  | Some expected -> (
    match token_id token with
    | Error _ as e -> e
    | Ok id -> (
      match Challenge.find t.challenge id with
      | Error e -> Error (Challenge_error e)
      | Ok None -> Error Invalid_token
      | Ok (Some record) when record.Challenge.metadata.email = Some expected -> Ok ()
      | Ok (Some _) -> Error Email_mismatch))

let consume t purpose ?expected token =
  match precheck_email t ?expected token with
  | Error _ as e -> e
  | Ok () -> (
    match Challenge.consume t.challenge ~purpose token with
    | Ok record -> Ok record
    | Error e -> Error (Challenge_error e))

let consume_verification t ?expected token = consume t Challenge.Email_verification ?expected token
let consume_login_link t ?expected token = consume t Challenge.Email_login ?expected token

type otp = {
  token : Challenge.token;
  code : string;
  record : Challenge.record;
  binding : binding;
}

let secure_random (n : int) : string =
  match open_in_bin "/dev/urandom" with
  | ic -> Fun.protect ~finally:(fun () -> close_in_noerr ic) (fun () -> really_input_string ic n)
  | exception Sys_error msg ->
    failwith ("Fennec.Accounts.Email: secure randomness unavailable (/dev/urandom): " ^ msg)

let random_code ~digits =
  if digits < 4 || digits > 12 then Error (Invalid_otp_config "OTP digits must be between 4 and 12")
  else
    let alphabet = "0123456789" in
    let len = String.length alphabet in
    let limit = 256 - (256 mod len) in
    let out = Bytes.create digits in
    let rec fill i =
      if i = digits then Ok (Bytes.unsafe_to_string out)
      else
        let byte = Char.code (secure_random 1).[0] in
        if byte >= limit then fill i
        else (
          Bytes.set out i alphabet.[byte mod len];
          fill (i + 1))
    in
    fill 0

(* Somebody may read or type a code wrong now and then. There are only a million of them. *)
let tries_at_a_code = 5

let issue_otp t ?ttl ?(digits = 6) b =
  match random_code ~digits with
  | Error _ as e -> e
  | Ok code -> (
    match
      Challenge.create t.challenge ~purpose:Challenge.Email_login ~metadata:(metadata b) ?ttl ~code ~max_attempts:tries_at_a_code ()
    with
    | Ok issued -> Ok { token = issued.token; code; record = issued.record; binding = b }
    | Error e -> Error (Challenge_error e))

let normalize_code code =
  let code = String.trim code in
  if code = "" || String.exists (function '0' .. '9' -> false | _ -> true) code then Error Invalid_otp_code
  else Ok code

let consume_otp t ~token ~code =
  Result.bind (normalize_code code) (fun code ->
      match Challenge.consume t.challenge ~purpose:Challenge.Email_login ~code token with
      | Error Challenge.Invalid_token -> Error Otp_mismatch
      | answer -> Result.map_error (fun e -> Challenge_error e) answer)

(* ---- inline tests ---- *)

let test_clock () =
  let t = ref 1_000. in
  ((fun () -> !t), fun x -> t := x)

let test_service ?(ttl = 60.) () =
  let now, set_now = test_clock () in
  let challenge =
    Challenge.make ~secret:"email-challenge-secret" ~store:(Challenge.memory_store ()) ~ttl ~now ()
  in
  (make ~challenge, set_now)

let ok = function Ok x -> x | Error e -> failwith (string_of_error e)

let%test "normalize lowercases and trims addresses" =
  normalize " ADA@Example.COM " = Ok "ada@example.com"

let%test "normalize rejects malformed addresses" =
  List.for_all
    (fun email -> Result.is_error (normalize email))
    [ ""; "ada"; "@example.com"; "ada@"; "ada@@example.com"; "ada @example.com" ]

let%test "identity delegates to verified email identity" =
  let address = ok (normalize "ADA@example.com") in
  match identity ~verified:true address with
  | Ok key -> Identity.is_verified_email key && Identity.subject key = "ada@example.com"
  | Error _ -> false

let%test "verification challenge is purpose-bound" =
  let t, _ = test_service () in
  let b = binding (ok (normalize "ada@example.com")) in
  match issue_verification t b with
  | Error _ -> false
  | Ok issued ->
    Result.is_ok (consume_verification t issued.token)
    && consume_verification t issued.token = Error (Challenge_error Challenge.Already_consumed)

let%test "login link cannot verify email" =
  let t, _ = test_service () in
  let b = binding (ok (normalize "ada@example.com")) in
  match issue_login_link t b with
  | Error _ -> false
  | Ok issued -> consume_verification t issued.token = Error (Challenge_error Challenge.Wrong_purpose)

let%test "expected email mismatch does not consume challenge" =
  let t, _ = test_service () in
  let ada = ok (normalize "ada@example.com") in
  let grace = ok (normalize "grace@example.com") in
  match issue_login_link t (binding ada) with
  | Error _ -> false
  | Ok issued ->
    consume_login_link t ~expected:grace issued.token = Error Email_mismatch
    && Result.is_ok (consume_login_link t ~expected:ada issued.token)

let%test "expired email challenge is rejected" =
  let t, set_now = test_service ~ttl:10. () in
  let b = binding (ok (normalize "ada@example.com")) in
  match issue_login_link t b with
  | Error _ -> false
  | Ok issued ->
    set_now 1_011.;
    consume_login_link t issued.token = Error (Challenge_error Challenge.Expired)

let%test "otp issue returns numeric code and consumes with token plus code" =
  let t, _ = test_service () in
  let b = binding (ok (normalize "ada@example.com")) in
  match issue_otp t ~digits:6 b with
  | Error _ -> false
  | Ok otp ->
    String.length otp.code = 6
    && String.for_all (function '0' .. '9' -> true | _ -> false) otp.code
    && Result.is_ok (consume_otp t ~token:otp.token ~code:otp.code)

let%test_unit "a code may be typed wrong a few times, and then a new one is needed" =
  let t, _ = test_service () in
  let b = binding (ok (normalize "ada@example.com")) in
  let after wrong_ones =
    let otp = ok (issue_otp t b) in
    let wrong = if otp.code = "000000" then "111111" else "000000" in
    for _ = 1 to wrong_ones do ignore (consume_otp t ~token:otp.token ~code:wrong) done;
    consume_otp t ~token:otp.token ~code:otp.code
  in
  Hunt_unit.check "four wrong ones" (Result.is_ok (after 4));
  Hunt_unit.check "five" (after 5 = Error (Challenge_error Challenge.Too_many_attempts))

let%test "the token of a code is no login link, and that of a link takes no code" =
  let t, _ = test_service () in
  let b = binding (ok (normalize "ada@example.com")) in
  let otp = ok (issue_otp t b) and link = ok (issue_login_link t b) in
  Result.is_error (consume_login_link t otp.token)
  && Result.is_error (consume_otp t ~token:link.token ~code:"123456")
  && Result.is_ok (consume_otp t ~token:otp.token ~code:otp.code)
  && Result.is_ok (consume_login_link t link.token)

let%test "otp rejects invalid digit configuration and code shape" =
  let t, _ = test_service () in
  let b = binding (ok (normalize "ada@example.com")) in
  Result.is_error (issue_otp t ~digits:3 b)
  &&
  match issue_otp t b with
  | Error _ -> false
  | Ok otp -> consume_otp t ~token:otp.token ~code:"12 34" = Error Invalid_otp_code
