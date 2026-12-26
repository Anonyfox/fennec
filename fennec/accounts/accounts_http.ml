(* accounts_http.ml — the HTTP/route surface: the *_paw route constructors (password reset,
   enrollment, email verification, magic-link + OTP login, MFA TOTP/backup-code, passkey
   register/assert, SCIM, OAuth/OIDC/SAML authorize+callback), the SCIM provisioning glue that
   drives create_user/attach/upsert from a SCIM sync (engine-side: it orchestrates the store, so
   it cannot move into the pure Accounts_scim feature without inverting the dependency), the JSON
   response helpers, and the BSON document accessors. Sits on top of every engine layer. Carved
   verbatim from accounts_base.ml. *)

open Accounts_types
open Accounts_secrets
open Accounts_identity_bridge
open Accounts_runtime
open Accounts_request
open Accounts_lifecycle
open Accounts_login
module%fixture F = Accounts_fixtures

(* why it failed is for the log, and not for the visitor *)
let tell_failed = function
  | Eio.Cancel.Cancelled _ as e -> raise e
  | Failure why -> tell_unless_sent (Error why)
  | e -> tell_unless_sent (Error (Printexc.to_string e))

let send_failed c e =
  tell_failed e;
  Conn.text ~status:500 c "The mail could not be sent. Please try again later."

(* a post-login destination the client may name ([next]) — only a LOCAL path: "/x", never "//host" or
   "/\\host" (protocol-relative) or a scheme, so the login form can't be turned into an open redirect *)
let safe_next = function
  | Some p when String.length p >= 1 && p.[0] = '/' && not (String.length p >= 2 && (p.[1] = '/' || p.[1] = '\\')) -> Some p
  | _ -> None

let%test "safe_next: local paths only (no open redirect)" =
  safe_next (Some "/admin?x=1") = Some "/admin?x=1"
  && safe_next (Some "//evil.example") = None && safe_next (Some "/\\evil.example") = None
  && safe_next (Some "https://evil.example") = None && safe_next (Some "") = None && safe_next None = None

(* where the form wants to go on *)
let onwards c success = Option.value (safe_next (Conn.param c "next")) ~default:success

(* Somebody asks for a mail to [account]. Too often is answered like any other time, only that none is sent. *)
let on_request t c ~success ~account work =
  let success = onwards c success in
  match Throttle.mail_allowed t.rate_limit ~ip:(Conn.remote_ip c) ~account:(selector_rate_key account) with
  | Ok () -> work ~success
  | Error _ -> Conn.redirect c success

let password_reset_request_paw t ?(email_param = "email") ~path ~success ~error ~send () =
  Paw.Route.post path (fun c ->
      match Conn.param c email_param with
      | None -> Conn.redirect c error
      | Some email -> (
        on_request t c ~success ~account:(By_email email) @@ fun ~success ->
        in_even_time @@ fun () ->
        match issue_password_reset t email with
        | Error _ -> Conn.redirect c error
        | Ok None -> Conn.redirect c success
        | Ok (Some reset) ->
          (* a failure is not shown either: it would say that there is an account *)
          (try send reset with e -> tell_failed e);
          Conn.redirect c success))

let%test "password_reset_request_paw sends only existing reset tokens and redirects" =
  let a = test_accounts () in
  let _ = create_user a ~username:"ada" ~email:"ada@example.com" ~password:"pw" () in
  let sent = ref None in
  let app =
    password_reset_request_paw a ~path:"/forgot" ~success:"/sent" ~error:"/error"
      ~send:(fun reset -> sent := Some reset.token)
      ()
  in
  let existing = Paw.run app (F.post_form "/forgot" "email=ada%40example.com") in
  let missing = Paw.run app (F.post_form "/forgot" "email=missing%40example.com") in
  existing.H.status = 303 && F.location existing = Some "/sent" && Option.is_some !sent
  && missing.H.status = 303 && F.location missing = Some "/sent"

let%test "password_reset_request_paw: that a mail could not be sent does not tell who has an account" =
  let a = test_accounts () in
  let _ = create_user a ~username:"ada" ~email:"ada@example.com" ~password:"pw" () in
  let app = password_reset_request_paw a ~path:"/forgot" ~success:"/sent" ~error:"/error" ~send:(fun _ -> failwith "mail.example.com does not answer") () in
  let answer email = let r = Paw.run app (F.post_form "/forgot" ("email=" ^ email)) in (r.H.status, F.location r, r.H.body) in
  answer "ada%40example.com" = answer "missing%40example.com"

let email_verification_request_paw t ?(email_param = "email") ~path ~success ~error ~send () =
  Paw.Route.post path (fun c ->
      match (user_id c, Conn.param c email_param) with
      | Some uid, Some email -> (
        on_request t c ~success ~account:(By_id uid) @@ fun ~success ->
        match issue_email_verification t uid email with
        | Error _ -> Conn.redirect c error
        | Ok issued -> (
          match send issued with
          | () -> Conn.redirect c success
          | exception exn -> send_failed c exn))
      | _ -> Conn.redirect c error)

let%test "email_verification_request_paw requires a logged-in user and sends a token" =
  let a = test_accounts () in
  match create_user a ~username:"ada" ~email:"ada@example.com" ~password:"pw" () with
  | Error _ -> false
  | Ok _ -> (
    match login_with_password a (By_username "ada") ~password:"pw" with
    | Error _ -> false
    | Ok (_, token) ->
      let sent = ref None in
      let app =
        Paw.seq
          [
            paw a ();
            email_verification_request_paw a ~path:"/verify/request" ~success:"/sent" ~error:"/error"
              ~send:(fun issued -> sent := Some issued.token)
              ();
          ]
      in
      let r =
        Paw.run app
          (H.make_request ~meth:H.POST ~path:"/verify/request"
             ~headers:
               [
                 ("content-type", "application/x-www-form-urlencoded");
                 ("Cookie", a.cookie ^ "=" ^ token);
               ]
             ~body:"email=ada%40example.com" ())
      in
      r.H.status = 303 && F.location r = Some "/sent" && Option.is_some !sent)

let append_query url params =
  let query =
    String.concat "&" (List.map (fun (key, value) -> H.percent_encode key ^ "=" ^ H.percent_encode value) params)
  in
  if query = "" then url
  else
    let sep = if String.contains url '?' then "&" else "?" in
    url ^ sep ^ query

let mfa_redirect target (step_up : login_step_up) =
  append_query target
    [
      ("mfaToken", Challenge.token_to_string step_up.step_up.token);
      ("userId", step_up.user.id);
    ]

let redirect_step_up c ?mfa_required ~error step_up =
  let target = Option.value ~default:error mfa_required in
  Conn.redirect c (mfa_redirect target step_up)

let redirect_login_completion t c ?mfa_required ~success ~error = function
  | Error _ -> Conn.redirect c error
  | Ok (Complete_login (_, session)) -> Conn.redirect (set_login_cookie t c session) success
  | Ok (Step_up_required step_up) -> redirect_step_up c ?mfa_required ~error step_up

let redirect_identity_completion t c ?mfa_required ~success ~error = function
  | Error _ -> Conn.redirect c error
  | Ok (Complete_identity_login login) -> Conn.redirect (set_login_cookie t c login.token) success
  | Ok (Identity_step_up_required step_up) -> redirect_step_up c ?mfa_required ~error step_up

(* the login field is a username or an email — the one input a sign-in form has *)
let login_selector login = if String.contains login '@' then By_email login else By_username login

(* a failed sign-in goes back to [error] still carrying a safe [next], so the retry lands where the
   visitor was headed too *)
let keep_next ~next_param next error =
  match next with
  | None -> error
  | Some n -> error ^ (if String.contains error '?' then "&" else "?") ^ next_param ^ "=" ^ Paw.Http.percent_encode n

let%test "a failed sign-in keeps the safe next" =
  keep_next ~next_param:"next" (Some "/post") "/login?error=1" = "/login?error=1&next=%2Fpost"
  && keep_next ~next_param:"next" None "/login?error=1" = "/login?error=1"

let password_login_paw t ?(login_param = "login") ?(password_param = "password") ?(next_param = "next") ?mfa_required
    ~path ~success ~error () =
  Paw.Route.post path (fun c ->
      let next = safe_next (Conn.param c next_param) in
      let error = keep_next ~next_param next error in
      match (Conn.param c login_param, Conn.param c password_param) with
      | Some login, Some password when login <> "" && password <> "" -> (
        let selector = login_selector (String.trim login) in
        (* the same throttle the DDP login charges (IP + account): a throttled attempt looks like a
           wrong password — no oracle *)
        match Throttle.login_allowed t.rate_limit ~ip:(Conn.remote_ip c) ~account:(selector_rate_key selector) with
        | Error _ -> Conn.redirect c error
        | Ok () ->
          let success = Option.value next ~default:success in
          redirect_login_completion t c ?mfa_required ~success ~error
            (login_with_password_completion t selector ~password))
      | _ -> Conn.redirect c error)

let logout_paw t ~path ~success () = Paw.Route.post path (fun c -> Conn.redirect (logout t c) success)

let password_reset_paw t ?(token_param = "token") ?(password_param = "password") ?mfa_required ~path
    ~success ~error () =
  Paw.Route.post path (fun c ->
      match (Conn.param c token_param, Conn.param c password_param) with
      | Some token, Some password -> (
        match reset_password_completion t (Challenge.token_of_string token) ~password with
        | result -> redirect_login_completion t c ?mfa_required ~success ~error result)
      | _ -> Conn.redirect c error)

let%fixture sent_to_mfa a user_id r =
  match F.location r with
  | None -> false
  | Some url -> (
    let params = F.url_query url in
    F.url_path url = "/mfa"
    && List.assoc_opt "userId" params = Some user_id
    &&
    match List.assoc_opt "mfaToken" params with
    | None -> false
    | Some token ->
      Result.is_ok (Mfa.consume_step_up (mfa_service a) ~expected_user:user_id (Challenge.token_of_string token)))

let%test "password_reset_paw sets a login cookie after consuming a reset token" =
  let a = test_accounts () in
  match create_user a ~username:"ada" ~email:"ada@example.com" ~password:"old" () with
  | Error _ -> false
  | Ok _ -> (
    match issue_password_reset a "ada@example.com" with
    | Error _ | Ok None -> false
    | Ok (Some reset) ->
      let app = password_reset_paw a ~path:"/reset" ~success:"/" ~error:"/reset-error" () in
      let body = "token=" ^ H.percent_encode (Challenge.token_to_string reset.token) ^ "&password=new" in
      let r = Paw.run app (F.post_form "/reset" body) in
      r.H.status = 303
      && F.location r = Some "/"
      && Paw.Headers.mem r.H.headers "set-cookie"
      && Result.is_ok (login_with_password a (By_username "ada") ~password:"new"))

let%test "password_reset_paw redirects to MFA without setting a login cookie" =
  let store = Accounts_store.memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:F.hasher () in
  match create_user a ~username:"ada" ~email:"ada@example.com" ~password:"old" () with
  | Error _ -> false
  | Ok u -> (
    ignore (store.mfa.Mfa.upsert (F.active_totp u.id));
    match issue_password_reset a "ada@example.com" with
    | Error _ | Ok None -> false
    | Ok (Some reset) ->
      let app = password_reset_paw a ~path:"/reset" ~success:"/" ~error:"/error" ~mfa_required:"/mfa" () in
      let body = "token=" ^ H.percent_encode (Challenge.token_to_string reset.token) ^ "&password=new" in
      let r = Paw.run app (F.post_form "/reset" body) in
      r.H.status = 303 && sent_to_mfa a u.id r
      && not (Paw.Headers.mem r.H.headers "set-cookie"))

let enrollment_paw t ?(token_param = "token") ?(password_param = "password") ?mfa_required ~path ~success
    ~error () =
  Paw.Route.post path (fun c ->
      match (Conn.param c token_param, Conn.param c password_param) with
      | Some token, Some password ->
        redirect_login_completion t c ?mfa_required ~success ~error
          (enroll_account_completion t (Challenge.token_of_string token) ~password)
      | _ -> Conn.redirect c error)

let%test "enrollment_paw sets the first password and login cookie" =
  let a = test_accounts () in
  match create_user a ~username:"ada" ~email:"ada@example.com" () with
  | Error _ -> false
  | Ok u -> (
    match issue_enrollment a u.id with
    | Error _ -> false
    | Ok enrollment ->
      let app = enrollment_paw a ~path:"/enroll" ~success:"/" ~error:"/error" () in
      let body = "token=" ^ H.percent_encode (Challenge.token_to_string enrollment.token) ^ "&password=pw" in
      let r = Paw.run app (F.post_form "/enroll" body) in
      r.H.status = 303
      && F.location r = Some "/"
      && Paw.Headers.mem r.H.headers "set-cookie"
      && Result.is_ok (login_with_password a (By_username "ada") ~password:"pw"))

let email_verification_paw t ?(token_param = "token") ?mfa_required ~path ~success ~error () =
  Paw.Route.get path (fun c ->
      match Conn.param c token_param with
      | None -> Conn.redirect c error
      | Some token -> (
        match verify_email_completion t (Challenge.token_of_string token) with
        | result -> redirect_login_completion t c ?mfa_required ~success ~error result))

let%test "email_verification_paw verifies email and sets a login cookie" =
  let a = test_accounts () in
  match create_user a ~username:"ada" ~email:"ada@example.com" ~password:"pw" () with
  | Error _ -> false
  | Ok u -> (
    match issue_email_verification a u.id "ada@example.com" with
    | Error _ -> false
    | Ok issued ->
      let app = email_verification_paw a ~path:"/verify" ~success:"/" ~error:"/verify-error" () in
      let r =
        Paw.run app
          (H.make_request ~meth:H.GET ~path:"/verify"
             ~query_string:("token=" ^ H.percent_encode (Challenge.token_to_string issued.token))
             ())
      in
      let verified =
        match a.store.users.find_user_by_id u.id with
        | Ok (Some user) -> List.exists (fun e -> e.address = "ada@example.com" && e.verified) user.emails
        | _ -> false
      in
      r.H.status = 302
      && F.location r = Some "/"
      && Paw.Headers.mem r.H.headers "set-cookie"
      && verified)

let%test "email_verification_paw redirects to MFA without setting a login cookie" =
  let store = Accounts_store.memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:F.hasher () in
  match create_user a ~username:"ada" ~email:"ada@example.com" ~password:"pw" () with
  | Error _ -> false
  | Ok u -> (
    ignore (store.mfa.Mfa.upsert (F.active_totp u.id));
    match issue_email_verification a u.id "ada@example.com" with
    | Error _ -> false
    | Ok issued ->
      let app = email_verification_paw a ~path:"/verify" ~success:"/" ~error:"/error" ~mfa_required:"/mfa" () in
      let r =
        Paw.run app
          (H.make_request ~meth:H.GET ~path:"/verify"
             ~query_string:("token=" ^ H.percent_encode (Challenge.token_to_string issued.token))
             ())
      in
      r.H.status = 302 && sent_to_mfa a u.id r
      && not (Paw.Headers.mem r.H.headers "set-cookie"))

let email_login_link_request_paw t ?(email_param = "email") ~path ~success ~error ~send () =
  Paw.Route.post path (fun c ->
      match Conn.param c email_param with
      | None -> Conn.redirect c error
      | Some raw_email -> (
        match Email.normalize raw_email with
        | Error _ -> Conn.redirect c error
        | Ok address ->
          on_request t c ~success ~account:(By_email raw_email) @@ fun ~success ->
          match Email.issue_login_link (email_service t ()) (Email.binding address) with
          | Error _ -> Conn.redirect c error
          | Ok issued -> (
            match send issued with
            | () -> Conn.redirect c success
            | exception exn -> send_failed c exn)))

let email_login_link_paw t ?(token_param = "token") ?allow_signup ?link_verified_email ?mfa_required ~path
    ~success ~error () =
  Paw.Route.get path (fun c ->
      let email = email_service t () in
      match Conn.param c token_param with
      | None -> Conn.redirect c error
      | Some token -> (
        redirect_identity_completion t c ?mfa_required ~success ~error
          (login_with_email_link_completion t email ?allow_signup ?link_verified_email (Challenge.token_of_string token))))

let%test "email magic-link paws issue and consume a login token" =
  let a = test_accounts () in
  let sent = ref None in
  let request =
    email_login_link_request_paw a ~path:"/email/request" ~success:"/sent" ~error:"/error"
      ~send:(fun issued -> sent := Some issued.token)
      ()
  in
  let requested = Paw.run request (F.post_form "/email/request" "email=ada%40example.com") in
  match !sent with
  | None -> false
  | Some token ->
    let consume = email_login_link_paw a ~allow_signup:true ~path:"/email/login" ~success:"/" ~error:"/error" () in
    let consumed =
      Paw.run consume
        (H.make_request ~meth:H.GET ~path:"/email/login"
           ~query_string:("token=" ^ H.percent_encode (Challenge.token_to_string token))
           ())
    in
    requested.H.status = 303
    && F.location requested = Some "/sent"
    && consumed.H.status = 302 (* the link is followed with a GET *)
    && F.location consumed = Some "/"
    && Paw.Headers.mem consumed.H.headers "set-cookie"

let%test "email magic-link paw redirects to MFA without setting a login cookie" =
  let store = Accounts_store.memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:F.hasher () in
  match create_user a ~username:"ada" ~email:"ada@example.com" ~password:"pw" () with
  | Error _ -> false
  | Ok u ->
    ignore (store.mfa.Mfa.upsert (F.active_totp u.id));
    let email = email_service a () in
    let address = match Email.normalize "ada@example.com" with Ok address -> address | Error _ -> assert false in
    (match Email.issue_login_link email (Email.binding address) with
    | Error _ -> false
    | Ok issued ->
      let consume =
        email_login_link_paw a ~allow_signup:true ~mfa_required:"/mfa" ~path:"/email/login" ~success:"/"
          ~error:"/error" ()
      in
      let r =
        Paw.run consume
          (H.make_request ~meth:H.GET ~path:"/email/login"
             ~query_string:("token=" ^ H.percent_encode (Challenge.token_to_string issued.token))
             ())
      in
      r.H.status = 302 && sent_to_mfa a u.id r
      && not (Paw.Headers.mem r.H.headers "set-cookie"))

let%test_unit "whoever is signed in and opens a link that was mailed to somebody else gives them no key" =
  let a = test_accounts () in
  let ada = Result.get_ok (create_user a ~username:"ada" ~password:"pw" ()) in
  let _, session = Result.get_ok (login_with_password a (By_id ada.id) ~password:"pw") in
  let mail = email_service a () in
  let link () = (Result.get_ok (Email.issue_login_link mail (Email.binding (Result.get_ok (Email.normalize "eve@example.com"))))).token in
  let app = Paw.seq [ paw a (); email_login_link_paw a ~allow_signup:true ~path:"/link" ~success:"/" ~error:"/error" () ] in
  let opened = F.browser ~cookies:[ (a.cookie, session) ] () app "/link" ("token=" ^ H.percent_encode (Challenge.token_to_string (link ()))) in
  Hunt_unit.check "it signs in whoever it was mailed to" (F.location opened = Some "/");
  let eve = Result.get_ok (login_with_email_link a mail (link ())) in
  Hunt_unit.check "who is somebody else" (eve.user.id <> ada.id && not eve.created)

(* The code comes by mail, and the browser that has asked for it keeps the other half: so a form needs nothing but the code. *)
let code_cookie t = t.cookie ^ "_code"

let email_otp_request_paw t ?(email_param = "email") ~path ~success ~error ~send () =
  Paw.Route.post path (fun c ->
      match Conn.param c email_param with
      | None -> Conn.redirect c error
      | Some raw_email -> (
        match Email.normalize raw_email with
        | Error _ -> Conn.redirect c error
        | Ok address ->
          on_request t c ~success ~account:(By_email raw_email) @@ fun ~success ->
          match Email.issue_otp (email_service t ()) (Email.binding address) with
          | Error _ -> Conn.redirect c error
          | Ok (issued : Email.otp) -> (
            match send issued with
            | () ->
              let token = Challenge.token_to_string issued.token in
              Conn.redirect (Conn.set_cookie c (code_cookie t) token ~path:t.path ~max_age:600 ~secure:(Conn.over_https c)) success
            | exception exn -> send_failed c exn)))

let%test "email_otp_request_paw: why a mail could not be sent is for the log" =
  let app = email_otp_request_paw (test_accounts ()) ~path:"/code" ~success:"/sent" ~error:"/error" ~send:(fun _ -> failwith "mail.example.com does not answer") () in
  let r = Paw.run app (F.post_form "/code" "email=ada%40example.com") in
  r.H.status = 500 && not (Hunt_unit.contains r.H.body "example.com")

let email_otp_paw t ?(token_param = "token") ?(code_param = "code") ?allow_signup ?link_verified_email
    ?mfa_required ~path ~success ~error () =
  Paw.Route.post path (fun c ->
      let email = email_service t () in
      let token = match Conn.param c token_param with None -> Conn.cookie c (code_cookie t) | given -> given in
      match (token, Conn.param c code_param) with
      | Some token, Some code -> (
        (* throttle OTP-code guesses (IP + the OTP token id) so the low-entropy 6-digit code can't be
           brute-forced over the token's lifetime; a throttled attempt looks like a bad code (no oracle) *)
        match Throttle.login_allowed t.rate_limit ~ip:(Conn.remote_ip c) ~account:(token_rate_key "otp" token) with
        | Error _ -> Conn.redirect c error
        | Ok () ->
          let login =
            login_with_email_otp_completion t email ?allow_signup ?link_verified_email ~token:(Challenge.token_of_string token) ~code:(String.trim code) ()
          in
          let c = if Result.is_ok login && Conn.cookie c (code_cookie t) <> None then Conn.delete_cookie c ~path:t.path (code_cookie t) else c in
          redirect_identity_completion t c ?mfa_required ~success:(onwards c success) ~error login)
      | _ -> Conn.redirect c error)

let%test "email otp paws issue and consume one-time codes" =
  let a = test_accounts () in
  let sent = ref None in
  let request =
    email_otp_request_paw a ~path:"/otp/request" ~success:"/sent" ~error:"/error"
      ~send:(fun issued -> sent := Some (issued.token, issued.code))
      ()
  in
  let requested = Paw.run request (F.post_form "/otp/request" "email=ada%40example.com") in
  match !sent with
  | None -> false
  | Some (token, code) ->
    let consume = email_otp_paw a ~allow_signup:true ~path:"/otp/login" ~success:"/" ~error:"/error" () in
    let body = "token=" ^ H.percent_encode (Challenge.token_to_string token) ^ "&code=" ^ H.percent_encode code in
    let consumed = Paw.run consume (F.post_form "/otp/login" body) in
    requested.H.status = 303
    && F.location requested = Some "/sent"
    && consumed.H.status = 303
    && F.location consumed = Some "/"
    && Paw.Headers.mem consumed.H.headers "set-cookie"

let%test "email otp paw redirects to MFA without setting a login cookie" =
  let store = Accounts_store.memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:F.hasher () in
  match create_user a ~username:"ada" ~email:"ada@example.com" ~password:"pw" () with
  | Error _ -> false
  | Ok u ->
    ignore (store.mfa.Mfa.upsert (F.active_totp u.id));
    let email = email_service a () in
    let address = match Email.normalize "ada@example.com" with Ok address -> address | Error _ -> assert false in
    (match Email.issue_otp email (Email.binding address) with
    | Error _ -> false
    | Ok issued ->
      let consume =
        email_otp_paw a ~allow_signup:true ~mfa_required:"/mfa" ~path:"/otp/login" ~success:"/"
          ~error:"/error" ()
      in
      let body =
        "token=" ^ H.percent_encode (Challenge.token_to_string issued.token) ^ "&code="
        ^ H.percent_encode issued.code
      in
	      let r = Paw.run consume (F.post_form "/otp/login" body) in
	      r.H.status = 303 && sent_to_mfa a u.id r
	      && not (Paw.Headers.mem r.H.headers "set-cookie"))

let step_up_code_paw t ~mfa_token_param ~code_param ~path ~success ~error complete =
  Paw.Route.post path (fun c ->
      match (Conn.param c mfa_token_param, Conn.param c code_param) with
      | Some token, Some code when Throttle.login_allowed t.rate_limit ~ip:(Conn.remote_ip c) ~account:(token_rate_key "step-up" token) = Ok () -> (
        match complete c (Challenge.token_of_string token) ~code with
        | Error _ -> Conn.redirect c error
        | Ok (_, session) -> Conn.redirect (set_login_cookie t c session) success)
      | _ -> Conn.redirect c error)

let mfa_totp_paw t ?(mfa_token_param = "mfaToken") ?(factor_param = "factor") ?(code_param = "code") ~path ~success ~error () =
  step_up_code_paw t ~mfa_token_param ~code_param ~path ~success ~error (fun c token ~code ->
      complete_login_step_up_totp t token ~totp_id:(Option.value (Conn.param c factor_param) ~default:"") ~code)

let%test "mfa_totp_paw completes step-up and sets a login cookie" =
  let store = Accounts_store.Store.minimongo () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:F.hasher () in
  match create_user a ~username:"ada" ~password:"pw" () with
  | Error _ -> false
  | Ok user -> (
    match enroll_totp a user.id with
    | Error _ -> false
    | Ok setup -> (
      let initial_code = Mfa.totp_code ~time:1_000. setup.totp in
      match confirm_totp_enrollment a setup.enrollment.id ~time:1_000. ~code:initial_code with
      | Error _ -> false
      | Ok active -> (
        match login_with_password_completion a (By_username "ada") ~password:"pw" with
        | Ok (Step_up_required step_up) ->
          let code = Mfa.totp_code setup.totp in
          let body =
            "mfaToken=" ^ H.percent_encode (Challenge.token_to_string step_up.step_up.token)
            ^ "&factor=" ^ H.percent_encode active.id ^ "&code=" ^ H.percent_encode code
          in
          let r =
            Paw.run
              (mfa_totp_paw a ~path:"/mfa/totp" ~success:"/" ~error:"/mfa" ())
              (F.post_form "/mfa/totp" body)
          in
          r.H.status = 303
          && F.location r = Some "/"
          &&
          (match Paw.Headers.get_all r.H.headers "set-cookie" with
          | set_cookie :: _ ->
            let c = paw a () (Conn.make (F.get ~headers:[ ("Cookie", F.cookie_of set_cookie) ] "/")) in
            user_id c = Some user.id
          | [] -> false)
        | _ -> false)))

let mfa_backup_code_paw t ?(mfa_token_param = "mfaToken") ?(code_param = "code") ~path ~success ~error () =
  step_up_code_paw t ~mfa_token_param ~code_param ~path ~success ~error (fun _ token ~code -> complete_login_step_up_backup t token ~code)

let%test_unit "whoever has the password of somebody else gets to try a few codes and no more" =
  let a, account, later = with_authenticators () in
  let uid, factor, code, sign_in = account "ada" in
  let backup = List.nth (Result.get_ok (regenerate_backup_codes a ~count:2 uid)).codes in
  let pages = Paw.seq [ mfa_totp_paw a ~path:"/code" ~success:"/" ~error:"/again" (); mfa_backup_code_paw a ~path:"/backup" ~success:"/" ~error:"/again" () ] in
  let opens page token code =
    let form = Printf.sprintf "mfaToken=%s&factor=%s&code=%s" (H.percent_encode (Challenge.token_to_string token)) factor code in
    Paw.Headers.mem (Paw.run pages (F.post_form page form)).H.headers "set-cookie"
  in
  let wrong = F.no_code [ code (); code ~steps:1 (); code ~steps:2 () ] in
  let guess page times token = Hunt_unit.check "a wrong one" (not (List.exists (fun _ -> opens page token wrong) (List.init times Fun.id))) in
  let typo = sign_in () in
  guess "/code" 4 typo;
  Hunt_unit.check "after four wrong ones the right one" (opens "/code" typo (code ()));
  let again = sign_in () in
  guess "/backup" 4 again;
  Hunt_unit.check "and then the count begins anew" (opens "/backup" again (backup 0));
  let guessed = sign_in () in
  guess "/code" 3 guessed;
  guess "/backup" 2 guessed;
  Hunt_unit.check "after five not even the right one, and signing in anew gives no new tries"
    (not (opens "/code" (sign_in ()) (code ~steps:1 ()) || opens "/backup" (sign_in ()) (backup 1)));
  later 900.;
  Hunt_unit.check "that sign-in is over" (not (opens "/code" guessed (code ~steps:1 ())));
  Hunt_unit.check "but some minutes later another one is good" (opens "/code" (sign_in ()) (code ~steps:1 ()))

let%test "mfa_backup_code_paw completes step-up and consumes one backup code" =
  let a = make ~secret:"accounts-test-secret" ~store:(Accounts_store.Store.minimongo ()) ~password_hasher:F.hasher () in
  match create_user a ~username:"ada" ~password:"pw" () with
  | Error _ -> false
  | Ok user -> (
    match regenerate_backup_codes a ~count:1 user.id with
    | Error _ -> false
    | Ok backup -> (
      match (backup.codes, login_with_password_completion a (By_username "ada") ~password:"pw") with
      | code :: _, Ok (Step_up_required step_up) ->
        let body =
          "mfaToken=" ^ H.percent_encode (Challenge.token_to_string step_up.step_up.token)
          ^ "&code=" ^ H.percent_encode code
        in
        let r =
          Paw.run
            (mfa_backup_code_paw a ~path:"/mfa/backup" ~success:"/" ~error:"/mfa" ())
            (F.post_form "/mfa/backup" body)
        in
        r.H.status = 303
        && F.location r = Some "/"
        && Paw.Headers.mem r.H.headers "set-cookie"
        && consume_backup_code a user.id ~code = Error (Login_rejected "Incorrect MFA code")
      | _ -> false))

let route_redirect c fallback requested = Conn.redirect c (Option.value requested ~default:fallback)

(* What a provider answers comes by an address, and an address can be passed on: whoever opens one that somebody else has made would be
   signed in as them, or give them a key to the own account. So a browser keeps which questions it has asked, and an answer is only taken
   from the one that has. Several tabs may ask at once, but the cookie does not grow without end. *)
let asked_cookie t = t.cookie ^ "_asked"
let question state = String.sub (sha256_hex (Challenge.token_to_string state)) 0 32
let asked t c = match Conn.cookie c (asked_cookie t) with Some questions -> String.split_on_char '.' questions | None -> []

let ask t c ?same_site state url =
  let questions = question state :: List.filteri (fun i _ -> i < 4) (asked t c) in
  let secure = Conn.over_https c in
  Conn.redirect (Conn.set_cookie c (asked_cookie t) (String.concat "." questions) ~path:t.path ~max_age:600 ~secure ?same_site) url

let has_asked t c state =
  let has = List.mem (question state) (asked t c) in
  if not has then
    Printf.eprintf
      "[accounts] %s: this browser has not asked for the answer that it brings. Somebody has passed the address on, or the sign-in began under \
       another host name than it ends.\n%!"
      (Conn.path c);
  has

(* Whom the answer is for: whoever was signed in when they asked, and still is. With nobody signed in it was a sign-in. *)
let still_there t c = function
  | Some uid when signed_in_now t c <> Some uid -> Error (Login_rejected "Who has asked is not signed in any more")
  | asked_by -> Ok asked_by

let json_error ?(status = 400) c reason =
  Conn.json ~status ~headers:[ ("Cache-Control", "no-store") ] c
    (Json.to_string (Json.Obj [ ("error", Json.String reason) ]))

let json_mfa_required c (step_up : login_step_up) =
  Conn.json ~status:409 ~headers:[ ("Cache-Control", "no-store") ] c
    (Json.to_string
       (Json.Obj
          [
            ("mfaRequired", Json.Bool true);
            ("userId", Json.String step_up.user.id);
            ("mfaToken", Json.String (Challenge.token_to_string step_up.step_up.token));
          ]))

let json_ok c fields =
  Conn.json ~headers:[ ("Cache-Control", "no-store") ] c (Json.to_string (Json.Obj fields))

let json_string key value = (key, Json.String value)
let json_bool key value = (key, Json.Bool value)
let json_opt_string key = function Some value -> [ json_string key value ] | None -> []
let req_body_json c = Json.parse_opt (Conn.req c).H.body
let json_member_string key json = Option.bind (Json.member key json) Json.to_string_opt

let json_member_list_strings key json =
  match Option.bind (Json.member key json) Json.to_list_opt with
  | None -> []
  | Some xs -> List.filter_map Json.to_string_opt xs

let nested_response json key =
  match Json.member "response" json with
  | Some response -> json_member_string key response
  | None -> None

let passkey_user_of_account (u : user) =
  let name =
    match u.username with
    | Some username -> username
    | None -> (
      match u.emails with email :: _ -> email.address | [] -> u.id)
  in
  Passkey.user ~id:u.id ~handle:u.id ~name ()

let passkey_registration_options_paw t relying_party ~path () =
  Paw.Route.get path (fun c ->
      match signed_in_now t c with
      | None -> json_error ~status:401 c "Unauthorized"
      | Some uid -> (
        match
          Result.bind (find_required_user t uid) (fun user ->
              Result.map_error
                (fun e -> Login_rejected (Passkey.string_of_error e))
                (passkey_user_of_account user))
        with
        | Error e -> json_error c (client_message e)
        | Ok user -> (
          match begin_passkey_registration t relying_party user with
          | Error e -> json_error c (client_message e)
          | Ok options -> Conn.json ~headers:[ ("Cache-Control", "no-store") ] c options.json)))

let%test "passkey registration option paw emits browser JSON for the current user" =
  let a = test_accounts () in
  match create_user a ~username:"ada" ~password:"pw" () with
  | Error _ -> false
  | Ok _ -> (
    match login_with_password a (By_username "ada") ~password:"pw" with
    | Error _ -> false
    | Ok (_, token) ->
      let app = passkey_registration_options_paw a (F.relying_party ()) ~path:"/passkeys/register/options" () in
      let r =
        Paw.run app
          (F.get ~headers:[ ("Cookie", a.cookie ^ "=" ^ token) ] "/passkeys/register/options")
      in
      r.H.status = 200
      && Paw.Headers.get r.H.headers "cache-control" = Some "no-store"
      &&
      match Json.parse_opt r.H.body with
      | Some json -> Option.is_some (json_member_string "token" json) && Option.is_some (Json.member "publicKey" json)
      | None -> false)

let passkey_registration_finish_paw t relying_party ~path () =
  Paw.Route.post path (fun c ->
      match (signed_in_now t c, req_body_json c) with
      | None, _ -> json_error ~status:401 c "Unauthorized"
      | _, None -> json_error c "Malformed JSON"
      | Some uid, Some json -> (
        match Option.map Challenge.token_of_string (json_member_string "token" json) with
        | None -> json_error c "Missing passkey token"
        | Some token -> (
          match finish_passkey_registration t relying_party ~user_id:uid ~token json with
          | Error e -> json_error c (client_message e)
          | Ok finished ->
            json_ok c
              [
                json_string "credentialId" finished.credential.Passkey.id;
                json_string "userId" finished.credential.user_id;
              ])))

let%test "passkey registration finish paw rejects malformed JSON cleanly" =
  let a = test_accounts () in
  match create_user a ~username:"ada" ~password:"pw" () with
  | Error _ -> false
  | Ok _ -> (
    match login_with_password a (By_username "ada") ~password:"pw" with
    | Error _ -> false
    | Ok (_, token) ->
      let app = passkey_registration_finish_paw a (F.relying_party ()) ~path:"/passkeys/register/finish" () in
      let r =
        Paw.run app
          (H.make_request ~meth:H.POST ~path:"/passkeys/register/finish"
             ~headers:[ ("Cookie", a.cookie ^ "=" ^ token); ("content-type", "application/json") ]
             ~body:{|{"token":"bad"}|} ())
      in
      r.H.status = 400 && Option.is_some (Json.parse_opt r.H.body))

let%test "whose session is over registers no passkey, though the cookie is still good" =
  let a = test_accounts () in
  let u = Result.get_ok (create_user a ~username:"ada" ~password:"pw" ()) in
  let _, token = Result.get_ok (login_with_password a (By_id u.id) ~password:"pw") in
  let rp = F.relying_party () in
  let app = Paw.seq [ passkey_registration_options_paw a rp ~path:"/options" (); passkey_registration_finish_paw a rp ~path:"/finish" () ] in
  let status meth path = (Paw.run app (H.make_request ~meth ~path ~headers:[ ("cookie", a.cookie ^ "=" ^ token) ] ~body:{|{"token":"bad"}|} ())).H.status in
  let both () = (status H.GET "/options", status H.POST "/finish") in
  let before = both () in
  ignore (logout_other_clients a u.id);
  before = (200, 400) && both () = (401, 401)

let passkey_assertion_options_paw t relying_party ~path () =
  Paw.Route.get path (fun c ->
      let c = paw t () c in
      let user_id = user_id c in
      let allowed_credentials =
        Option.map
          (fun user_id ->
            t.store.passkeys.Passkey.list ~user_id () |> List.map (fun (credential : Passkey.credential) -> credential.id))
          user_id
      in
      match begin_passkey_assertion t ?user_id ?allowed_credentials relying_party with
      | Error e -> json_error c (client_message e)
      | Ok options -> Conn.json ~headers:[ ("Cache-Control", "no-store") ] c options.json)

let passkey_assertion_finish_paw t relying_party ~path () =
  Paw.Route.post path (fun c ->
      let c = paw t () c in
      match req_body_json c with
      | None -> json_error c "Malformed JSON"
      | Some json -> (
        match Option.map Challenge.token_of_string (json_member_string "token" json) with
        | None -> json_error c "Missing passkey token"
        | Some token -> (
          match finish_passkey_assertion_completion t relying_party ~token json with
          | Error e -> json_error c (client_message e)
          | Ok (Identity_step_up_required user) -> json_mfa_required c user
          | Ok (Complete_identity_login login) ->
            let c = set_login_cookie t c login.token in
            json_ok c
              [
                json_string "id" login.user.id;
                json_string "token" login.token;
                json_bool "created" login.created;
              ])))

let mfa_passkey_assertion_options_paw t relying_party ~path () =
  Paw.Route.get path (fun c ->
      let c = paw t () c in
      let user_id = user_id c in
      let allowed_credentials =
        Option.map
          (fun user_id ->
            t.store.passkeys.Passkey.list ~user_id ()
            |> List.map (fun (credential : Passkey.credential) -> credential.id))
          user_id
      in
      match begin_passkey_assertion t ?user_id ?allowed_credentials relying_party with
      | Error e -> json_error c (client_message e)
      | Ok options -> Conn.json ~headers:[ ("Cache-Control", "no-store") ] c options.json)

let mfa_passkey_assertion_finish_paw t relying_party ~path () =
  Paw.Route.post path (fun c ->
      let c = paw t () c in
      match req_body_json c with
      | None -> json_error c "Malformed JSON"
      | Some json -> (
        match
          ( Option.map Challenge.token_of_string (json_member_string "mfaToken" json),
            Option.map Challenge.token_of_string (json_member_string "token" json) )
        with
        | None, _ -> json_error c "Missing MFA token"
        | _, None -> json_error c "Missing passkey token"
        | Some mfa_token, Some token -> (
          match Result.bind (verify_passkey_factor t relying_party ~token json) (complete_login_step_up t mfa_token) with
          | Error e -> json_error ~status:403 c (client_message e)
          | Ok (user, session) ->
            let c = set_login_cookie t c session in
            json_ok c [ json_string "id" user.id; json_string "token" session ])))

let scim_bearer c =
  match Conn.req_header c "authorization" with
  | Some value ->
    let prefix = "Bearer " in
    if String.length value > String.length prefix
       && String.sub value 0 (String.length prefix) = prefix
    then Some (String.sub value (String.length prefix) (String.length value - String.length prefix))
    else None
  | None -> None

let scim_connection_for_request t c =
  match scim_bearer c with
  | None -> Error (Login_rejected "Missing SCIM bearer token")
  | Some bearer -> (
    match
      List.find_opt
        (fun connection -> Result.is_ok (Scim.authenticate connection ~bearer_token:bearer))
        (t.store.scim.Scim.list_connections ())
    with
    | None -> Error (Login_rejected "Invalid SCIM bearer token")
    | Some connection -> Ok connection)

let scim_result r = Result.map_error (fun e -> Login_rejected (Scim.string_of_error e)) r
let store_result r = Result.map_error (fun e -> Store_error e) r

(* the account that is linked with a person of a directory *)
let scim_linked t key = Option.map (fun link -> link.Identity.user_id) (t.store.identities.Identity.find key)

let create_scim_account t key (user : Scim.user) =
  let created =
    Result.bind (create_user t ~username:user.user_name ?email:(List.nth_opt user.emails 0) ()) (fun account ->
        attach_identity t.store.identities ~verified_at:(now ()) ~created_at:(now ()) ~user_id:account.id key
        |> Result.map (fun _ -> account.id))
  in
  match created with
  | Ok _ -> created
  | Error e -> Option.to_result ~none:e (scim_linked t key) (* another request about the same person was faster *)

(* Whoever the directory counts in is a member and can sign in. Whoever it does not is no member and cannot, and their sessions are over.
   What has been decided here stays: the role of a member, and that an account is suspended. *)
let set_scim_access t (connection : Scim.connection) ~user_id (user : Scim.user) =
  let ( let* ) = Result.bind in
  let* said = scim_result (Scim.membership connection ~user_id user) in
  let turn (m : Org.membership) = Some { m with status = said.status; external_id = said.external_id; updated_at = Some (now ()) } in
  let* member = store_result (t.store.orgs.Org.update_membership ~org_id:said.org_id ~user_id turn) in
  let* () = if member = None && user.active then store_result (t.store.orgs.upsert_membership said) else Ok () in
  let was, status = if user.active then (Disabled, Active) else (Active, Disabled) in
  match change_user_status t user_id ~is_meant:(( = ) was) status with
  | Error User_not_found when not user.active -> Ok ()
  | changed -> Result.map ignore changed

(* The account follows what the directory says of a person by now. It is made when the directory counts them in for the first time. If that
   was so already ([was]), nothing is touched: what has been changed here since then holds. *)
let rec follow_scim_user t (connection : Scim.connection) ~was (user : Scim.user) =
  let ( let* ) = Result.bind in
  let* key = scim_result (Scim.identity connection user) in
  let was_active = Option.fold ~none:false ~some:(fun (was : Scim.user) -> was.active) was in
  let* () =
    match scim_linked t key with
    | None when not user.active -> Ok ()
    | Some _ when user.active && was_active -> Ok ()
    | Some user_id -> set_scim_access t connection ~user_id user
    | None -> Result.bind (create_scim_account t key user) (fun user_id -> set_scim_access t connection ~user_id user)
  in
  (* another request may have said something else meanwhile, or that there is no such person any more *)
  match t.store.scim.Scim.find_user ~connection_id:connection.id ~external_id:user.external_id with
  | Some now when now.active <> user.active -> follow_scim_user t connection ~was:(Some user) now
  | None when user.active && connection.allow_deprovision -> follow_scim_user t connection ~was:(Some user) { user with active = false }
  | _ -> Ok user

(* What [change] makes of the person whom the directory knows by then, in one step: a request that gives them another name and one that
   deactivates them cannot undo each other. Tells what they were before, too. *)
let change_scim_user t (connection : Scim.connection) ~external_id change =
  let was = ref None in
  let step existing =
    was := existing;
    Result.bind (change existing) (fun incoming ->
        Scim.plan_user connection ~existing ~incoming
        |> Result.map (function
             | Scim.No_user_change -> incoming
             | Create_user user | Update_user { after = user; _ } | Deprovision_user { after = user; _ } -> user))
  in
  Result.map (fun user -> (!was, user)) (t.store.scim.Scim.change_user ~connection_id:connection.id ~external_id step)

let change_scim_group t (connection : Scim.connection) ~external_id change =
  t.store.scim.Scim.change_group ~connection_id:connection.id ~external_id (fun existing ->
      Result.bind (change existing) (fun incoming ->
          Result.map (fun _ -> incoming) (Scim.plan_group ~existing ~incoming:(Some incoming))))

let delete_scim_user t (connection : Scim.connection) ~external_id =
  let ( let* ) = Result.bind in
  let* gone = scim_result (Scim.user ~external_id ~user_name:external_id ~active:false ()) in
  let* _ = store_result (t.store.scim.Scim.delete_user ~connection_id:connection.id ~external_id) in
  if connection.allow_deprovision then Result.map ignore (follow_scim_user t connection ~was:None gone) else Ok ()

let scim_resource_path ~prefix path =
  let prefix = Paw.Path.plain prefix in
  if not (Paw.Path.covers prefix path) then None
  else
    let above = if prefix = "/" then 0 else String.length prefix in
    match Paw.Path.names (String.sub path above (String.length path - above)) with
    | [ "ServiceProviderConfig" ] -> Some `ServiceProviderConfig
    | [ "ResourceTypes" ] -> Some `ResourceTypes
    | [ "Schemas" ] -> Some `Schemas
    | [ "Users" ] -> Some (`Users None)
    | [ "Users"; id ] -> Some (`Users (Some id))
    | [ "Groups" ] -> Some (`Groups None)
    | [ "Groups"; id ] -> Some (`Groups (Some id))
    | _ -> None

let scim_paw t ~prefix () : Paw.t =
 fun c ->
  match scim_resource_path ~prefix (Conn.path c) with
  | None -> c
  | Some `ServiceProviderConfig -> Conn.json c (Json.to_string Scim.scim_service_provider_config_json)
  | Some `ResourceTypes -> Conn.json c (Json.to_string Scim.scim_resource_types_json)
  | Some `Schemas -> Conn.json c (Json.to_string Scim.scim_schemas_json)
  | Some resource -> (
    match scim_connection_for_request t c with
    | Error e -> json_error ~status:401 c (client_message e)
    | Ok connection -> (
      let answer ?status show = function
        | Ok resource -> Conn.json ?status c (Json.to_string (show resource))
        | Error (Scim.Unknown_resource as e) -> json_error ~status:404 c (Scim.string_of_error e)
        | Error (Store_error e) -> json_error c (client_message (Store_error e))
        | Error e -> json_error c (Scim.string_of_error e)
      in
      let answer_user ?status = function
        | Error _ as e -> answer Scim.scim_user_json e
        | Ok (was, (user : Scim.user)) -> (
          match follow_scim_user t connection ~was user with
          | Ok user -> answer ?status Scim.scim_user_json (Ok user)
          | Error e ->
            (* somebody who could not get an account is not known either, or the directory would take it for done *)
            if was = None then ignore (t.store.scim.Scim.delete_user ~connection_id:connection.id ~external_id:user.external_id);
            json_error c (client_message e))
      in
      let patched patch ops = function None -> Error Scim.Unknown_resource | Some resource -> patch resource ops in
      match (Conn.meth c, resource, req_body_json c) with
      | H.GET, `Users None, _ ->
        json_ok c
          [
            ( "Resources",
              Json.List
                (List.map Scim.scim_user_json
                   (t.store.scim.Scim.list_users ~connection_id:connection.id ())) );
          ]
      | H.GET, `Users (Some external_id), _ ->
        t.store.scim.find_user ~connection_id:connection.id ~external_id
        |> Option.to_result ~none:Scim.Unknown_resource
        |> answer Scim.scim_user_json
      | H.POST, `Users None, Some json | H.PUT, `Users (Some _), Some json ->
        let put (user : Scim.user) = change_scim_user t connection ~external_id:user.external_id (fun _ -> Ok user) in
        answer_user ~status:201 (Result.bind (Scim.scim_user_of_json json) put)
      | H.PATCH, `Users (Some external_id), Some json ->
        let patch ops = change_scim_user t connection ~external_id (patched Scim.apply_user_patch ops) in
        answer_user (Result.bind (Scim.scim_user_patch_of_json json) patch)
      | H.DELETE, `Users (Some external_id), _ -> (
        match delete_scim_user t connection ~external_id with
        | Ok () -> Conn.text ~status:204 c ""
        | Error e -> json_error c (client_message e))
      | H.GET, `Groups None, _ ->
        json_ok c
          [
            ( "Resources",
              Json.List
                (List.map Scim.scim_group_json
                   (t.store.scim.Scim.list_groups ~connection_id:connection.id ())) );
          ]
      | H.GET, `Groups (Some external_id), _ ->
        t.store.scim.find_group ~connection_id:connection.id ~external_id
        |> Option.to_result ~none:Scim.Unknown_resource
        |> answer Scim.scim_group_json
      | H.POST, `Groups None, Some json | H.PUT, `Groups (Some _), Some json ->
        let put (group : Scim.group) = change_scim_group t connection ~external_id:group.external_id (fun _ -> Ok group) in
        answer ~status:201 Scim.scim_group_json (Result.bind (Scim.scim_group_of_json json) put)
      | H.PATCH, `Groups (Some external_id), Some json ->
        let patch ops = change_scim_group t connection ~external_id (patched Scim.apply_group_patch ops) in
        answer Scim.scim_group_json (Result.bind (Scim.scim_group_patch_of_json json) patch)
      | H.DELETE, `Groups (Some external_id), _ ->
        ignore (t.store.scim.Scim.delete_group ~connection_id:connection.id ~external_id);
        Conn.text ~status:204 c ""
      | _, _, None -> json_error c "Malformed JSON"
      | _ -> json_error ~status:405 c "Unsupported SCIM operation"))

(* SCIM deprovision = the IdP offboarding the user. It must OFFBOARD: disabling the Fennec account
   (so it cannot log in again) and killing its live sessions — not merely flip the SCIM sync row's
   [active] flag. These two guards provision a user, mint a live session for the Fennec account, then
   deprovision (PATCH active:false / DELETE) and assert the session is dead ([verify_token]) AND the
   account is disabled (a fresh [finish_login] is rejected). They FAIL on the pre-fix engine, which
   left the Fennec user Active with a live session. *)
let%fixture scim_headers_ = [ ("authorization", "Bearer very-secret-scim-token"); ("content-type", "application/json") ]

let%fixture scim_deprovision_fixture_ ?allow_deprovision () =
  let store = Accounts_store.Store.minimongo () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:F.hasher ~validate_every_request:false () in
  let org = match create_org a ~id:"acme" ~name:"Acme" () with Ok org -> org | Error _ -> failwith "org" in
  let connection =
    match Scim.connection ?allow_deprovision ~id:"corp" ~org_id:org.id ~bearer_token:"very-secret-scim-token" () with
    | Ok c -> c
    | Error e -> failwith (Scim.string_of_error e)
  in
  ignore ((Accounts_store.Store.scim store).upsert_connection connection);
  let app = scim_paw a ~prefix:"/scim" () in
  let _ =
    Paw.run app
      (H.make_request ~meth:H.POST ~path:"/scim/Users" ~headers:scim_headers_
         ~body:{|{"externalId":"ext-1","userName":"ada","active":true,"emails":["ada@example.com"],"groups":[]}|}
         ())
  in
  (* the provisioned Fennec account, and a live session minted for it (SCIM users have no password,
     so mint via finish_login — the same session a SCIM/OIDC login would yield) *)
  match (Accounts_store.Store.users store).find_user_by_email "ada@example.com" with
  | Ok (Some user) -> (
    match finish_login a ~strategy:"scim" user with
    | Ok (_, token) -> (a, app, user, token)
    | Error e -> failwith (string_of_error e))
  | _ -> failwith "scim user not provisioned"

(* a fresh login attempt for the (now-deprovisioned) account: re-fetch the record (a real login path
   loads the user) and try to mint a session. A Disabled account is rejected. *)
let%fixture attempt_fresh_login_ a uid =
  match find_required_user a uid with
  | Error _ as e -> e
  | Ok user -> Result.map (fun _ -> ()) (finish_login a ~strategy:"scim" user)

let%fixture scim_ask_ app ?body meth path =
  (Paw.run app (H.make_request ~meth ~path:("/scim/" ^ path) ~headers:scim_headers_ ?body ())).H.status

let%fixture scim_person_ ?(active = true) name =
  Printf.sprintf {|{"externalId":"ext-1","userName":"%s","active":%b,"emails":["%s@example.com"],"groups":[]}|} name active name

let%test_unit "at whatever moment another server steps in: what may happen once happens once [budget 3000ms: some hundred turns]" =
  let ok what = function Ok x -> x | Error e -> failwith (what ^ ": " ^ string_of_error e) in
  let here, there, between = F.two_servers () in
  let a = make ~secret:"accounts-test-secret" ~store:here ~password_hasher:F.hasher () in
  let b = make ~secret:"accounts-test-secret" ~store:there ~password_hasher:F.hasher () in
  let count = ref 0 in
  let fresh name = incr count; name ^ string_of_int !count in
  let account () = let name = fresh "ada" in ok "create" (create_user b ~username:name ~email:(name ^ "@example.com") ~password:"old" ()) in
  (* [scenario ()] makes everything anew and gives what this server does, what the other one does, and what has to be true of both answers.
     The other one steps in after the first step of this one in the database, in the next turn after the second, and so on. *)
  let at_every_moment what scenario =
    let rec turn step =
      let this, other, right = scenario () in
      let left = ref step and answer = ref None in
      between := (fun () -> decr left; if !left = 0 then answer := Some (other ()));
      let mine = Fun.protect ~finally:(fun () -> between := ignore) this in
      match !answer with
      | None -> Hunt_unit.check (what ^ ": there is a moment to step in") (step > 1)
      | Some others ->
        Hunt_unit.check (Printf.sprintf "%s, after step %d" what step) (right (Result.is_ok mine) (Result.is_ok others));
        turn (step + 1)
    in
    turn 1
  in
  let one_of_them mine others = mine <> others in
  at_every_moment "a link for a new password" (fun () ->
      let u = account () in
      let issued = Option.get (ok "issue" (issue_password_reset b (List.hd u.emails).address)) in
      let reset t password () = reset_password t issued.token ~password in
      (reset a "mine", reset b "others", one_of_them));
  (* a password is only set in the place of the one that it was decided by: whoever comes second has to begin anew *)
  let opens (u : user) password = Result.is_ok (login_with_password b (By_id u.id) ~password) in
  let link_for (u : user) = (Option.get (ok "issue" (issue_password_reset b (List.hd u.emails).address))).token in
  at_every_moment "a stranger who changes the password while its owner sets another by a link" (fun () ->
      let u = account () in
      let token = link_for u in
      ( (fun () -> change_password a u.id ~old_password:"old" ~new_password:"stranger"),
        (fun () -> reset_password b token ~password:"owner"),
        fun changed taken_back ->
          one_of_them changed taken_back
          && (taken_back || Result.is_ok (reset_password b (link_for u) ~password:"owner"))
          && opens u "owner" && not (opens u "stranger") ));
  at_every_moment "a password that is set by a link while it is changed" (fun () ->
      let u = account () in
      let token = link_for u in
      ( (fun () -> reset_password a token ~password:"mine"),
        (fun () -> change_password b u.id ~old_password:"old" ~new_password:"others"),
        fun mine others -> one_of_them mine others && opens u (if mine then "mine" else "others") ));
  at_every_moment "two links for a new password" (fun () ->
      let u = account () in
      let first = link_for u and second = link_for u in
      ( (fun () -> reset_password a first ~password:"mine"),
        (fun () -> reset_password b second ~password:"others"),
        fun mine others -> one_of_them mine others && opens u (if mine then "mine" else "others") ));
  at_every_moment "a password that is changed twice" (fun () ->
      let u = account () in
      let change t new_password () = change_password t u.id ~old_password:"old" ~new_password in
      (change a "mine", change b "others", fun mine others -> one_of_them mine others && opens u (if mine then "mine" else "others")));
  at_every_moment "a first password that is set by two links" (fun () ->
      let name = fresh "bob" in
      let u = ok "create" (create_user b ~username:name ~email:(name ^ "@example.com") ()) in
      let link () = (ok "issue" (issue_enrollment b u.id)).token in
      let first = link () and second = link () in
      ( (fun () -> enroll_account a first ~password:"mine"),
        (fun () -> enroll_account b second ~password:"others"),
        fun mine others -> one_of_them mine others && opens u (if mine then "mine" else "others") ));
  at_every_moment "guesses at a code" (fun () ->
      let service store = Challenge.make ~secret:"accounts-test-secret" ~store () in
      let issued = Result.get_ok (Challenge.create (service there.challenges) ~purpose:Challenge.Email_login ~max_attempts:3 ()) in
      let wrong = Challenge.token_of_string (issued.record.id ^ ".wrong") in
      let guess store () = Challenge.consume (service store) ~purpose:Challenge.Email_login wrong in
      let attempts () = match there.challenges.find issued.record.id with Ok (Some r) -> r.attempts | _ -> -1 in
      (guess here.challenges, guess there.challenges, fun _ _ -> attempts () = 2));
  at_every_moment "a link that is used while it is taken back" (fun () ->
      let service store = Challenge.make ~secret:"accounts-test-secret" ~store () in
      let issued = Result.get_ok (Challenge.create (service there.challenges) ~purpose:Challenge.Email_login ()) in
      let revoke () = match Challenge.revoke (service there.challenges) issued.record.id with Ok true -> Ok () | _ -> Error () in
      ((fun () -> Result.map_error ignore (Challenge.consume (service here.challenges) ~purpose:Challenge.Email_login issued.token)), revoke, one_of_them));
  let org () = let id = fresh "org" in ignore (ok "org" (create_org b ~id ~name:id ())); id in
  let is_member org_id (u : user) = org_membership b ~org_id u.id <> None in
  let invited () =
    let u = account () and org_id = org () in
    let issued = ok "invite" (issue_org_invite b ~org_id ~email:(List.hd u.emails).address ~role:"viewer" ()) in
    (u, org_id, issued)
  in
  at_every_moment "an invite that is accepted while it is taken back" (fun () ->
      let u, org_id, issued = invited () in
      ( (fun () -> accept_org_invite a issued.token ~user_id:u.id),
        (fun () -> revoke_org_invite b issued.invite.id),
        fun mine others -> one_of_them mine others && is_member org_id u = mine ));
  at_every_moment "an invite that is taken back while it is accepted" (fun () ->
      let u, org_id, issued = invited () in
      ( (fun () -> revoke_org_invite a issued.invite.id),
        (fun () -> accept_org_invite b issued.token ~user_id:u.id),
        fun mine others -> one_of_them mine others && is_member org_id u = others ));
  at_every_moment "a member who gets another role and is removed" (fun () ->
      let u = account () and org_id = org () in
      ignore (ok "member" (add_org_member b ~org_id ~user_id:u.id ()));
      ( (fun () -> set_org_member_role a ~org_id ~user_id:u.id "owner"),
        (fun () -> remove_org_member b ~org_id ~user_id:u.id ()),
        fun _ removed -> removed && not (is_member org_id u) ));
  at_every_moment "a member of an organization that is deleted" (fun () ->
      let u = account () and org_id = org () in
      ( (fun () -> add_org_member a ~org_id ~user_id:u.id ()),
        (fun () -> delete_org b org_id),
        fun _ deleted -> deleted && not (is_member org_id u) ));
  at_every_moment "an organization that is deleted while somebody joins" (fun () ->
      let u = account () and org_id = org () in
      ( (fun () -> delete_org a org_id),
        (fun () -> add_org_member b ~org_id ~user_id:u.id ()),
        fun deleted _ -> deleted && not (is_member org_id u) ));
  at_every_moment "a passkey and a copy of it" (fun () ->
      let u = account () in
      let credential = F.passkey_credential ~id:(fresh "key") u.id in
      ignore (ok "passkey" (register_passkey_credential b credential));
      let used : Passkey.assertion =
        { credential = { credential with sign_count = 2l; last_used_at = Some 2_000. }; user_present = true; user_verified = false;
          backup_eligible = false; backed_up = false }
      in
      ((fun () -> login_with_passkey_assertion a used), (fun () -> login_with_passkey_assertion b used), one_of_them));
  at_every_moment "a code of an authenticator app" (fun () ->
      let u = account () in
      let enrolled = ok "totp" (enroll_totp b u.id) in
      let code time = Mfa.totp_code ~time enrolled.totp in
      ignore (ok "confirm" (confirm_totp_enrollment b ~time:1_000. enrolled.enrollment.id ~code:(code 1_000.)));
      let verify t () = verify_totp_factor t ~time:2_000. enrolled.enrollment.id ~code:(code 2_000.) in
      (verify a, verify b, one_of_them));
  at_every_moment "a backup code" (fun () ->
      let u = account () in
      let generated = ok "codes" (regenerate_backup_codes b u.id) in
      let use t () = consume_backup_code t u.id ~code:(List.hd generated.codes) in
      (use a, use b, one_of_them));
  at_every_moment "one address for two accounts" (fun () ->
      let email = fresh "bob" ^ "@example.com" in
      let sign_up t () = create_user t ~email () in
      (sign_up a, sign_up b, one_of_them));
  at_every_moment "one identity for two accounts" (fun () ->
      let mine = account () and others = account () in
      let key = F.verified_email_key (fresh "eve" ^ "@example.com") in
      let attach t (u : user) () = attach_identity t.store.identities ~created_at:1_000. ~user_id:u.id key in
      (attach a mine, attach b others, one_of_them));
  at_every_moment "an address that two accounts add" (fun () ->
      let mine = account () and others = account () and email = fresh "new" ^ "@example.com" in
      let add t (u : user) () = add_email t u.id email in
      (add a mine, add b others, one_of_them));
  at_every_moment "an address that is confirmed while it is removed" (fun () ->
      let u = account () in
      let address = (List.hd u.emails).address in
      let issued = ok "issue" (issue_email_verification b u.id address) in
      let has_it () = match there.users.find_user_by_id u.id with Ok (Some u) -> u.emails <> [] | _ -> true in
      let is_linked () = there.identities.Identity.find (F.verified_email_key address) <> None in
      ( (fun () -> verify_email a issued.token),
        (fun () -> remove_email b ~allow_last:true u.id address),
        fun _ removed -> removed && (not (has_it ())) && not (is_linked ()) ));
  (* what a directory says of Eve, and who joins its group *)
  let directory ?(known = true) () =
    let org_id = org () and name = fresh "eve" in
    let bearer_token = "the secret of " ^ org_id in
    ignore (there.scim.upsert_connection (Result.get_ok (Scim.connection ~id:org_id ~org_id ~bearer_token ())));
    let says t what () =
      let patch = Printf.sprintf {|{"Operations":[{"op":"%s","path":"%s","value":%s}]}|} in
      let meth, path, body =
        match what with
        | `Eve -> (H.POST, "Users", Printf.sprintf {|{"externalId":"eve","userName":"%s","active":true}|} name)
        | `Eve_is_gone -> (H.DELETE, "Users/eve", "")
        | `Name -> (H.PATCH, "Users/eve", patch "replace" "displayName" {|"Eve"|})
        | `Active now -> (H.PATCH, "Users/eve", patch "replace" "active" (string_of_bool now))
        | `Group -> (H.POST, "Groups", {|{"externalId":"eng","displayName":"Engineering","members":["ada"]}|})
        | `Joins who -> (H.PATCH, "Groups/eng", patch "add" "members" (Printf.sprintf {|[{"value":"%s"}]|} who))
      in
      let headers = [ ("authorization", "Bearer " ^ bearer_token); ("content-type", "application/json") ] in
      let answer = Paw.run (scim_paw t ~prefix:"/scim" ()) (H.make_request ~meth ~path:("/scim/" ^ path) ~headers ~body ()) in
      if answer.H.status < 300 then Ok () else Error answer.status
    in
    if known then ignore (says b `Eve ());
    let eve () = Option.get (there.scim.find_user ~connection_id:org_id ~external_id:"eve") in
    let is what =
      let account = Option.get (ok "find" (there.users.find_user_by_username name)) in
      let member = Option.map (fun (m : Org.membership) -> m.status) (there.orgs.find_membership ~org_id ~user_id:account.id) in
      match what with
      | `In -> account.status = Active && member = Some Org.Active_member
      | `Out -> account.status = Disabled && member = Some Org.Disabled
    in
    let members () = (Option.get (there.scim.find_group ~connection_id:org_id ~external_id:"eng")).members in
    (says, eve, is, members)
  in
  at_every_moment "a person who gets a name and is deactivated" (fun () ->
      let says, eve, is, _ = directory () in
      (says a `Name, says b (`Active false), fun mine others -> mine && others && (eve ()).display_name = Some "Eve" && is `Out));
  at_every_moment "a person who is deactivated and gets a name" (fun () ->
      let says, eve, is, _ = directory () in
      (says a (`Active false), says b `Name, fun mine others -> mine && others && (eve ()).display_name = Some "Eve" && is `Out));
  at_every_moment "a person who is activated and deactivated again" (fun () ->
      let says, eve, is, _ = directory () in
      ignore (says b (`Active false) ());
      (says a (`Active true), says b (`Active false), fun mine others -> mine && others && is (if (eve ()).active then `In else `Out)));
  at_every_moment "a person who is activated and taken out" (fun () ->
      let says, _, is, _ = directory () in
      ignore (says b (`Active false) ());
      (says a (`Active true), says b `Eve_is_gone, fun _ others -> others && is `Out));
  at_every_moment "a new person who is sent twice" (fun () ->
      let says, _, is, _ = directory ~known:false () in
      (says a `Eve, says b `Eve, fun mine _ -> mine && is `In));
  at_every_moment "two who come into a group" (fun () ->
      let says, _, _, members = directory () in
      ignore (says b `Group ());
      (says a (`Joins "bob"), says b (`Joins "eve"), fun mine others ->
        mine && others && List.sort compare (members ()) = [ "ada"; "bob"; "eve" ]));
  let sessions what this other =
    at_every_moment what (fun () ->
        let u = account () in
        let old = snd (ok "sign in" (login_with_password b (By_email (List.hd u.emails).address) ~password:"old")) in
        let made = ref [ old ] in
        ( (fun () -> Result.map (fun (_, token) -> made := token :: !made) (this u old)),
          (fun () -> other u old),
          fun _ done_ -> done_ && List.for_all (fun token -> Result.is_error (verify_token b token)) !made ))
  in
  let sign_in (u : user) _ = login_with_password a (By_email (List.hd u.emails).address) ~password:"old" in
  let renew _ old = login_with_token a old in
  let new_password (u : user) _ = set_password b u.id ~password:"new" in
  let close (u : user) _ = Result.map ignore (disable_user b u.id) in
  sessions "a sign-in and a new password" sign_in new_password;
  sessions "a sign-in while the account is closed" sign_in close;
  sessions "a session that is renewed, and a new password" renew new_password;
  sessions "a session that is renewed while the account is closed" renew close;
  let sign_out (u : user) old =
    let is_it (s : session_info) = Result.map (fun (now : session) -> now.sid) (verify_session b old) = Ok s.session_id in
    let session = List.find is_it (ok "sessions" (list_sessions b u.id)) in
    revoke_session b ~user_id:u.id ~session_id:session.session_id
  in
  sessions "a session that is renewed while it is signed out" renew sign_out

let%test "scim_paw exposes discovery metadata without provisioning auth" =
  let app = scim_paw (test_accounts ()) ~prefix:"/scim" () in
  let get path = H.make_request ~meth:H.GET ~path () in
  let service = Paw.run app (get "/scim/ServiceProviderConfig") in
  let resource_types = Paw.run app (get "/scim/ResourceTypes") in
  let schemas = Paw.run app (get "/scim/Schemas") in
  let users = Paw.run app (get "/scim/Users") in
  service.H.status = 200
  && resource_types.H.status = 200
  && schemas.H.status = 200
  && users.H.status = 401
  && (Paw.run app (get "//scim/%55sers/")).H.status = 401
  && (Paw.run (scim_paw (test_accounts ()) ~prefix:"//scim/" ()) (get "/scim/Users")).H.status = 401
  &&
  match (Json.parse_opt service.H.body, Json.parse_opt resource_types.H.body, Json.parse_opt schemas.H.body) with
  | Some service, Some resource_types, Some schemas ->
    Option.is_some (Json.member "patch" service)
    && Option.is_some (Json.member "Resources" resource_types)
    && Option.is_some (Json.member "Resources" schemas)
  | _ -> false

let%test "scim_paw provisions accounts users memberships and directory state" =
  let store = Accounts_store.Store.minimongo () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:F.hasher () in
  let org = match create_org a ~id:"acme" ~name:"Acme" () with Ok org -> org | Error _ -> failwith "org" in
  let connection =
    match Scim.connection ~id:"corp" ~org_id:org.id ~bearer_token:"very-secret-scim-token" () with
    | Ok c -> c
    | Error e -> failwith (Scim.string_of_error e)
  in
  ignore ((Accounts_store.Store.scim store).upsert_connection connection);
  let app = scim_paw a ~prefix:"/scim" () in
  let body =
    {|{"externalId":"ext-1","userName":"ada","active":true,"emails":["ada@example.com"],"groups":["eng"]}|}
  in
  let r =
    Paw.run app
      (H.make_request ~meth:H.POST ~path:"/scim/Users"
         ~headers:[ ("authorization", "Bearer very-secret-scim-token"); ("content-type", "application/json") ]
         ~body ())
  in
  let stored_scim = (Accounts_store.Store.scim store).find_user ~connection_id:"corp" ~external_id:"ext-1" in
  let stored_user = (Accounts_store.Store.users store).find_user_by_email "ada@example.com" in
  r.H.status = 201
  && Option.is_some stored_scim
  &&
  match stored_user with
  | Ok (Some user) ->
    Option.is_some ((Accounts_store.Store.orgs store).find_membership ~org_id:"acme" ~user_id:user.id)
    &&
    let key = F.identity_ok (Identity.scim ~org_id:"acme" ~external_id:"ext-1") in
    Option.is_some ((Accounts_store.Store.identities store).find key)
  | _ -> false

let%test "scim_paw applies user and group PATCH operations" =
  let store = Accounts_store.Store.minimongo () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:F.hasher () in
  let org = match create_org a ~id:"acme" ~name:"Acme" () with Ok org -> org | Error _ -> failwith "org" in
  let connection =
    match Scim.connection ~id:"corp" ~org_id:org.id ~bearer_token:"very-secret-scim-token" () with
    | Ok c -> c
    | Error e -> failwith (Scim.string_of_error e)
  in
  ignore ((Accounts_store.Store.scim store).upsert_connection connection);
  let app = scim_paw a ~prefix:"/scim" () in
  let headers = [ ("authorization", "Bearer very-secret-scim-token"); ("content-type", "application/json") ] in
  let _ =
    Paw.run app
      (H.make_request ~meth:H.POST ~path:"/scim/Users" ~headers
         ~body:
           {|{"externalId":"ext-1","userName":"ada","active":true,"emails":["ada@example.com"],"groups":["eng"]}|}
         ())
  in
  let _ =
    Paw.run app
      (H.make_request ~meth:H.POST ~path:"/scim/Groups" ~headers
         ~body:{|{"externalId":"eng","displayName":"Engineering","members":["ext-1"]}|} ())
  in
  let user_patch =
    Paw.run app
      (H.make_request ~meth:H.PATCH ~path:"/scim/Users/ext-1" ~headers
         ~body:
           {|{"Operations":[{"op":"replace","path":"active","value":false},{"op":"add","path":"emails","value":[{"value":"ADA2@example.com"}]}]}|}
         ())
  in
  let group_patch =
    Paw.run app
      (H.make_request ~meth:H.PATCH ~path:"/scim/Groups/eng" ~headers
         ~body:{|{"Operations":[{"op":"add","path":"members","value":[{"value":"ext-2"}]}]}|} ())
  in
  match
    ( (Accounts_store.Store.scim store).find_user ~connection_id:"corp" ~external_id:"ext-1",
      (Accounts_store.Store.scim store).find_group ~connection_id:"corp" ~external_id:"eng" )
  with
  | Some user, Some group ->
    user_patch.H.status = 200
    && group_patch.H.status = 200
    && not user.Scim.active
    && user.emails = [ "ada2@example.com"; "ada@example.com" ]
    && group.members = [ "ext-1"; "ext-2" ]
  | _ -> false

let%test "scim PATCH active:false disables the Fennec account and kills its live sessions" =
  let a, app, user, token = scim_deprovision_fixture_ () in
  (* the session authenticates before deprovision *)
  verify_token a token = Ok user.id
  && (let r =
        Paw.run app
          (H.make_request ~meth:H.PATCH ~path:"/scim/Users/ext-1" ~headers:scim_headers_
             ~body:{|{"Operations":[{"op":"replace","path":"active","value":false}]}|} ())
      in
      r.H.status = 200)
  (* the live session is terminated and the account can no longer start a new one *)
  && verify_token a token = Error Invalid_token
  && (match find_required_user a user.id with Ok u -> u.status = Disabled | Error _ -> false)
  && attempt_fresh_login_ a user.id = Error (Login_rejected "Account is not active")

let%test_unit "the account follows the directory, and what has been decided here stays" =
  let a, app, user, _ = scim_deprovision_fixture_ () in
  let patch name value () =
    scim_ask_ app H.PATCH "Users/ext-1" ~body:(Printf.sprintf {|{"Operations":[{"op":"replace","path":"%s","value":%s}]}|} name value)
  in
  let deactivate = patch "active" "false" and activate = patch "active" "true" and rename = patch "displayName" {|"Ada"|} in
  let create () = scim_ask_ app H.POST "Users" ~body:(scim_person_ "ada") in
  let state () =
    match (find_required_user a user.id, a.store.orgs.find_membership ~org_id:"acme" ~user_id:user.id) with
    | Ok u, Some m -> Printf.sprintf "%s, %s %s" (string_of_user_status u.status) (if m.status = Org.Active_member then "in as" else "out as") m.role
    | _ -> "not found"
  in
  let says what asked ~answer ~expected =
    Hunt_unit.check_eq (what ^ ": the answer") ~show:string_of_int ~expected:answer ~got:(asked ());
    Hunt_unit.check_eq what ~show:Fun.id ~expected ~got:(state ())
  in
  says "deactivated" deactivate ~answer:200 ~expected:"disabled, out as member";
  says "activated again" activate ~answer:200 ~expected:"active, in as member";
  ignore (set_org_member_role a ~org_id:"acme" ~user_id:user.id "viewer");
  says "another name" rename ~answer:200 ~expected:"active, in as viewer";
  says "deleted" (fun () -> scim_ask_ app H.DELETE "Users/ext-1") ~answer:204 ~expected:"disabled, out as viewer";
  says "and gone" rename ~answer:404 ~expected:"disabled, out as viewer";
  says "sent anew" create ~answer:201 ~expected:"active, in as viewer";
  ignore (disable_user a user.id);
  says "disabled here, and sent once more" create ~answer:201 ~expected:"disabled, in as viewer";
  ignore (suspend_user a user.id);
  says "deactivated while it is suspended here" deactivate ~answer:200 ~expected:"suspended, out as viewer";
  says "activated while it is suspended here" activate ~answer:200 ~expected:"suspended, in as viewer"

let%test_unit "whoever cannot get an account is not known to the directory's side either, and gets one later" =
  let a, app, ada, _ = scim_deprovision_fixture_ () in
  ignore (scim_ask_ app H.DELETE "Users/ext-1");
  let person = {|{"externalId":"ext-2","userName":"ada","active":true}|} in
  let known () = scim_ask_ app H.GET "Users/ext-2" and named name = Result.get_ok (a.store.users.find_user_by_username name) in
  Hunt_unit.check "the name is taken" (scim_ask_ app H.POST "Users" ~body:person = 400 && known () = 404);
  ignore (set_username a ada.id (Some "ada.old"));
  Hunt_unit.check "it is free" (scim_ask_ app H.POST "Users" ~body:person = 201 && known () = 200);
  Hunt_unit.check "an account of its own" (match named "ada" with Some u -> u.id <> ada.id && u.status = Active | None -> false);
  let eve active = Printf.sprintf {|{"externalId":"ext-3","userName":"eve","active":%b}|} active in
  Hunt_unit.check "not active yet, so no account" (scim_ask_ app H.POST "Users" ~body:(eve false) = 201 && named "eve" = None);
  Hunt_unit.check "active now" (scim_ask_ app H.PUT "Users/ext-3" ~body:(eve true) = 201 && named "eve" <> None)

let%test "a directory that may not close accounts does not, whichever way it asks" =
  let a, app, user, _ = scim_deprovision_fixture_ ~allow_deprovision:false () in
  let is_active () = match find_required_user a user.id with Ok u -> u.status = Active | Error _ -> false in
  scim_ask_ app H.PUT "Users/ext-1" ~body:(scim_person_ ~active:false "ada") = 201
  && is_active ()
  && scim_ask_ app H.DELETE "Users/ext-1" = 204
  && is_active ()

let%test "scim DELETE /Users disables the Fennec account and kills its live sessions" =
  let a, app, user, token = scim_deprovision_fixture_ () in
  verify_token a token = Ok user.id
  && (let r =
        Paw.run app (H.make_request ~meth:H.DELETE ~path:"/scim/Users/ext-1" ~headers:scim_headers_ ())
      in
      r.H.status = 204)
  && verify_token a token = Error Invalid_token
  && (match find_required_user a user.id with Ok u -> u.status = Disabled | Error _ -> false)
  && attempt_fresh_login_ a user.id = Error (Login_rejected "Account is not active")

let oauth_authorize_paw t ?(redirect_param = "redirect") ~path ~error provider () =
  Paw.Route.get path (fun c ->
      let oauth = OAuth.make ~challenge:(challenge_service t ()) in
      let redirect = safe_next (Conn.param c redirect_param) in
      match OAuth.authorize oauth ?user_id:(signed_in_now t c) ?redirect provider with
      | Error _ -> Conn.redirect c error
      | Ok issued -> ask t c issued.OAuth.state issued.url)

(* Apply a provider's optional role-map to a freshly-logged-in user. The mapped role strings are
   persisted through the same audited path as admin/SCIM role changes (a successful change emits its
   own [Role_change] audit event). A role-map failure — an invalid role name, or a store error — is
   non-fatal to the login (the session is already valid) but must not vanish: on [Error] we record a
   [Role_change] / [Failure] audit event with the reason + the attempted role strings, so a misconfig
   shows up in the audit trail instead of being silently dropped. [None] is inert. *)
let apply_role_map t role_map principal user_id =
  match role_map with
  | None -> ()
  | Some f -> (
    let roles = f principal in
    match set_roles_from_strings t user_id roles with
    | Ok _ -> ()
    | Error e ->
      record_audit ~target_user_id:user_id ~mechanism:(Audit.Custom_mechanism "roles")
        ~metadata:[ ("action", "sso_role_map"); ("roles", String.concat "," roles); ("error", string_of_error e) ]
        t Audit.Role_change (Audit.System "sso-role-map") (Audit.Failure (string_of_error e)))

(* the answer of a provider to this browser: what was asked, who it is there, and whom that is for here *)
let oauth_answer t c provider ~exchange =
  let ( let* ) = Result.bind in
  let oauth = OAuth.make ~challenge:(challenge_service t ()) in
  match OAuth.parse_callback (Conn.req c).H.query_string with
  | Error _ -> Error "invalid_callback"
  | Ok (OAuth.Callback_error _) -> Error "provider_error"
  | Ok (OAuth.Code { state; _ }) when not (has_asked t c state) -> Error "invalid_state"
  | Ok (OAuth.Code { code; state }) ->
    let* state = Result.map_error (fun _ -> "invalid_state") (OAuth.consume_state oauth ~expected_provider:provider.OAuth.name state) in
    let* facts = Result.map_error (fun (_ : error) -> "exchange_failed") (exchange state ~code) in
    let* current_user_id = Result.map_error (fun (_ : error) -> "login_rejected") (still_there t c state.OAuth.user_id) in
    Ok (state, facts, current_user_id)

let oauth_callback_paw t ?(link_verified_email = true) ?role_map ~path ~success ~error provider ~exchange () =
  Paw.Route.get path (fun c ->
      match oauth_answer t c provider ~exchange with
      | Error _ -> Conn.redirect c error
      | Ok (state, facts, current_user_id) -> (
        match
          login_with_identity t ?current_user_id ~allow_signup:true ~link_verified_email ~strategy:("oauth:" ^ provider.name) facts
        with
        | Error _ -> Conn.redirect c error
        | Ok login ->
          apply_role_map t role_map facts login.user.id;
          route_redirect (set_login_cookie t c login.token) success state.redirect))

let%test "oauth route helpers redirect to provider then resolve callback" =
  let a = test_accounts () in
  let provider = F.oauth_provider () in
  let authorize = oauth_authorize_paw a provider ~path:"/oauth/start" ~error:"/oauth/error" () in
  let browser = F.browser () in
  let start = browser authorize "/oauth/start" "" in
  match Option.bind (F.location start) (fun url -> F.query_param url "state") with
  | None -> false
  | Some state ->
    let key = match Identity.oauth ~provider:"github" ~subject:"ada" with Ok key -> key | Error _ -> assert false in
    let callback =
      oauth_callback_paw a provider ~path:"/oauth/callback" ~success:"/" ~error:"/oauth/error"
        ~exchange:(fun (_state : OAuth.state) ~code ->
          if code = "ok" then Ok (external_identity key ~email:"ada@example.com" ~email_verified:true)
          else Error (Login_rejected "bad_code"))
        ()
    in
    let r =
      browser callback "/oauth/callback" ("code=ok&state=" ^ H.percent_encode state)
    in
    r.H.status = 302 && F.location r = Some "/" && Paw.Headers.mem r.H.headers "set-cookie"

(* a provider role_map that yields an INVALID role string must not silently vanish: the login still
   completes (the session is already valid), but the dropped role-map failure is surfaced as a
   Role_change / Failure audit event (the D3 observability fix). *)
let%test "oauth callback role_map failure is surfaced to the audit log, login still succeeds" =
  let store = Accounts_store.Store.minimongo () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:F.hasher () in
  let provider = F.oauth_provider () in
  let authorize = oauth_authorize_paw a provider ~path:"/oauth/start" ~error:"/oauth/error" () in
  let browser = F.browser () in
  let start = browser authorize "/oauth/start" "" in
  match Option.bind (F.location start) (fun url -> F.query_param url "state") with
  | None -> false
  | Some state ->
    let key = match Identity.oauth ~provider:"github" ~subject:"ada" with Ok key -> key | Error _ -> assert false in
    let callback =
      oauth_callback_paw a provider ~path:"/oauth/callback" ~success:"/" ~error:"/oauth/error"
        ~role_map:(fun _facts -> [ "not a valid role!" ])
        ~exchange:(fun (_state : OAuth.state) ~code ->
          if code = "ok" then Ok (external_identity key ~email:"ada@example.com" ~email_verified:true)
          else Error (Login_rejected "bad_code"))
        ()
    in
    let r =
      browser callback "/oauth/callback" ("code=ok&state=" ^ H.percent_encode state)
    in
    (* login still succeeds — the role-map failure is non-fatal *)
    r.H.status = 302
    && F.location r = Some "/"
    && Paw.Headers.mem r.H.headers "set-cookie"
    &&
    (* …and a Role_change / Failure audit event was recorded for the new user *)
    match (Accounts_store.Store.users store).find_user_by_email "ada@example.com" with
    | Ok (Some user) -> (
      match Audit.list ~target_user_id:user.id ~kind:Audit.Role_change (Accounts_store.Store.audit store) with
      | [ event ] ->
        (match event.outcome with Audit.Failure _ -> true | _ -> false)
        && event.actor = Audit.System "sso-role-map"
        && List.assoc_opt "action" event.metadata = Some "sso_role_map"
        && List.assoc_opt "roles" event.metadata = Some "not a valid role!"
      | _ -> false)
    | _ -> false

let oidc_authorize_paw t ?(redirect_param = "redirect") ~path ~error (connection : Oidc.connection) () =
  Paw.Route.get path (fun c ->
      let oidc = Oidc.make ~challenge:(challenge_service t ()) in
      let redirect = safe_next (Conn.param c redirect_param) in
      match Oidc.authorize oidc ?user_id:(signed_in_now t c) ?redirect connection with
      | Error _ -> Conn.redirect c error
      | Ok issued -> ask t c issued.Oidc.state issued.url)

let oidc_callback_paw t ?(link_verified_email = true) ?role_map ~path ~success ~error (connection : Oidc.connection) ~exchange () =
  if connection.org_id <> None && connection.domains = [] then
    Printf.eprintf
      "[accounts] the OIDC connection %S is that of an organization and does not name the ~domains it speaks for, so its people do not get into an account that they have here already\n%!"
      connection.id;
  Paw.Route.get path (fun c ->
      let oidc = Oidc.make ~challenge:(challenge_service t ()) in
      match Oidc.parse_callback (Conn.req c).H.query_string with
      | Error _ -> Conn.redirect c error
      | Ok (Oidc.Callback_error _) -> Conn.redirect c error
      | Ok (Oidc.Code { state; _ }) when not (has_asked t c state) -> Conn.redirect c error
      | Ok (Oidc.Code { code; state }) -> (
        match Oidc.consume_state oidc ~expected_connection:connection.Oidc.id state with
        | Error _ -> Conn.redirect c error
        | Ok state -> (
          match Result.bind (exchange state ~code) (fun who -> Result.map (fun whom -> (who, whom)) (still_there t c state.Oidc.user_id)) with
          | Error _ -> Conn.redirect c error
          | Ok (principal, current_user_id) -> (
            match
              login_with_oidc t ?current_user_id ~allow_signup:connection.allow_jit ~link_verified_email
                principal
            with
            | Error _ -> Conn.redirect c error
            | Ok login ->
              apply_role_map t role_map principal login.user.id;
              route_redirect (set_login_cookie t c login.token) success state.redirect))))

let%test "oidc route helpers redirect to provider then resolve callback" =
  let a = test_accounts () in
  let connection = F.oidc_connection () in
  let authorize = oidc_authorize_paw a connection ~path:"/oidc/start" ~error:"/oidc/error" () in
  let browser = F.browser () in
  let start = browser authorize "/oidc/start" "" in
  match Option.bind (F.location start) (fun url -> F.query_param url "state") with
  | None -> false
  | Some state ->
    let callback =
      oidc_callback_paw a connection ~path:"/oidc/callback" ~success:"/" ~error:"/oidc/error"
        ~exchange:(fun (state : Oidc.state) ~code ->
          if code <> "ok" then Error (Login_rejected "bad_code")
          else
            let claims =
              {
                Oidc.issuer = "https://idp.test";
                subject = "ada";
                audience = [ "client" ];
                authorized_party = None;
                expires_at = Unix.gettimeofday () +. 600.;
                not_before = None;
                issued_at = None;
                nonce = Some state.nonce;
                email = Some "ada@example.com";
                email_verified = Some true;
                hosted_domain = None;
                tenant = None;
                groups = [];
              }
            in
            Result.map_error (fun e -> Login_rejected (Oidc.string_of_error e))
              (Oidc.validate_claims connection state claims))
        ()
    in
    let r =
      browser callback "/oidc/callback" ("code=ok&state=" ^ H.percent_encode state)
    in
    r.H.status = 302 && F.location r = Some "/" && Paw.Headers.mem r.H.headers "set-cookie"

(* Bounce page for the OAuth-over-DDP popup: post the JSON result to the opener (same-origin only,
   via window.location.origin) and close. credentialToken/secret are URI-safe base64, so the JSON
   embeds safely in the inline script; '<' is still escaped defensively against a future charset
   change. The opener listens for a {fennecOAuth: ...} message and calls [login {oauth}]. *)
let oauth_popup_response c (payload : Json.t) =
  let data = Json.to_string payload |> String.split_on_char '<' |> String.concat "\\u003c" in
  Conn.html c
    (Printf.sprintf
       {html|<!doctype html><html><head><meta charset="utf-8"><title>Signing in…</title></head><body>
<script>(function(){var d=%s;try{if(window.opener)window.opener.postMessage(JSON.stringify({fennecOAuth:d}),window.location.origin);}catch(e){}window.close();})();</script>
<p>You can close this window.</p></body></html>|html}
       data)

(* Like [oauth_callback_paw] but completes over DDP: resolves the user and hands a single-use
   {credentialToken, credentialSecret} pair back to the opener instead of setting a cookie and
   redirecting. Mount this when the OAuth popup should finish inside an SPA without a full-page
   reload; the SPA replays the pair through the [login {oauth}] method. *)
let oauth_callback_popup_paw t ?(link_verified_email = true) ~path provider ~exchange () =
  Paw.Route.get path (fun c ->
      let fail reason = oauth_popup_response c (Json.Obj [ ("error", Json.String reason) ]) in
      match oauth_answer t c provider ~exchange with
      | Error reason -> fail reason
      | Ok (_, facts, current_user_id) -> (
        match
          resolve_external_user t ?current_user_id ~allow_signup:true ~link_verified_email ~strategy:("oauth:" ^ provider.name) facts
        with
        | Error _ -> fail "login_rejected"
        | Ok user -> (
          match issue_oauth_credential t ~user_id:user.id ~provider:provider.name () with
          | Error _ -> fail "credential_failed"
          | Ok (credential_token, credential_secret) ->
            oauth_popup_response c
              (Json.Obj
                 [ ("credentialToken", Json.String credential_token); ("credentialSecret", Json.String credential_secret) ]))))

(* An answer of a provider comes by an address. Eve lets the provider answer her, keeps the address for herself, and gets Ada to open it. *)
let%fixture providers_ ?(oidc = F.oidc_connection ()) a =
  let oauth = F.oauth_provider () in
  let subject code = if code = "" then Error (Login_rejected "no code") else Ok code in
  let oauth_facts _ ~code =
    Result.map (fun subject -> external_identity (Result.get_ok (Identity.oauth ~provider:"github" ~subject))) (subject code)
  in
  let oidc_facts (state : Oidc.state) ~code =
    let claims subject =
      let email = if String.contains subject '@' then Some subject else None in
      { Oidc.issuer = "https://idp.test"; subject; audience = [ "client" ]; authorized_party = None; expires_at = now () +. 600.; not_before = None;
        issued_at = None; nonce = Some state.nonce; email; email_verified = Some (email <> None); hosted_domain = Some "acme.test"; tenant = None; groups = [] }
    in
    Result.bind (subject code) (fun subject ->
        Result.map_error (fun e -> Login_rejected (Oidc.string_of_error e)) (Oidc.validate_claims oidc state (claims subject)))
  in
  let error = "/error" and success = "/home" in
  let app =
    Paw.seq
      [ paw a ();
        oauth_authorize_paw a oauth ~path:"/oauth" ~error ();
        oauth_callback_paw a oauth ~path:"/oauth/callback" ~success ~error ~exchange:oauth_facts ();
        oauth_callback_popup_paw a oauth ~path:"/oauth/popup" ~exchange:oauth_facts ();
        oidc_authorize_paw a oidc ~path:"/oidc" ~error ();
        oidc_callback_paw a oidc ~path:"/oidc/callback" ~success ~error ~exchange:oidc_facts () ]
  in
  let ask browser ?(query = "") from = Option.get (F.query_param (Option.get (F.location (browser app from query))) "state") in
  let answer browser at ~state ~who = browser app at ("code=" ^ who ^ "&state=" ^ H.percent_encode state) in
  (ask, answer)

let%test_unit "the answer of a provider counts in the browser that has asked, and for whoever has asked [budget 250ms: many accounts]" =
  List.iter
    (fun (from, back) ->
      let a = test_accounts () in
      let ask, answer = providers_ a in
      let ada = Result.get_ok (create_user a ~username:"ada" ~password:"pw" ()) in
      let signed_in () = [ (a.cookie, snd (Result.get_ok (login_with_password a (By_id ada.id) ~password:"pw"))) ] in
      let keys () = List.filter (fun (l : Identity.link) -> Identity.kind l.key <> Identity.Password) (a.store.identities.Identity.list ~user_id:ada.id ()) in
      let check what holds = Hunt_unit.check (back ^ ": " ^ what) holds in
      let refused (r : H.response) = F.location r = Some "/error" || Hunt_unit.contains r.body {|{"error":|} in
      (* Eve asks, without an account or with one of her own, and Ada opens the address of the answer *)
      let eve = Result.get_ok (create_user a ~username:"eve" ~password:"pw" ()) in
      let eves = [ (a.cookie, snd (Result.get_ok (login_with_password a (By_id eve.id) ~password:"pw"))) ] in
      List.iter
        (fun cookies ->
          let state = ask (F.browser ~cookies ()) from in
          let opened = answer (F.browser ~cookies:(signed_in ()) ()) back ~state ~who:"eve" in
          check "Eve has no key to Ada's account" (refused opened && keys () = []);
          check "and nobody is signed in as Eve" (refused (answer (F.browser ()) back ~state ~who:"eve")))
        [ []; eves ];
      (* Ada asks for herself *)
      let browser = F.browser ~cookies:(signed_in ()) () in
      let first = ask browser from in
      let second = ask browser from in
      ignore (logout_other_clients a ada.id);
      check "who is signed out meanwhile adds no key" (refused (answer browser back ~state:first ~who:"ada") && keys () = []);
      let browser = F.browser ~cookies:(signed_in ()) () in
      check "nor does the question of another browser" (refused (answer browser back ~state:second ~who:"ada") && keys () = []);
      let state = ask browser from in
      check "her own answer is taken" (not (refused (answer browser back ~state ~who:"ada")) && List.length (keys ()) = 1);
      check "once" (refused (answer browser back ~state ~who:"ada")))
    [ ("/oauth", "/oauth/callback"); ("/oauth", "/oauth/popup"); ("/oidc", "/oidc/callback") ]

let%test_unit "the provider of a customer opens the accounts of its own people, and of nobody else" =
  let a = test_accounts () in
  let account email = (Result.get_ok (comes_by_ "google" a email)).user.id in
  let ada = account "ada@example.com" and bob = account "bob@acme.test" in
  let keys user_id = List.length (a.store.identities.Identity.list ~user_id ()) in
  let says ?domains who =
    let acme =
      Result.get_ok
        (Oidc.connection ~id:"acme" ~issuer:"https://idp.test" ~authorize_url:"https://idp.test/auth" ~client_id:"client"
           ~redirect_uri:"https://app.test/oidc/callback" ~org_id:"acme" ?domains ())
    in
    let ask, answer = providers_ ~oidc:acme a in
    let browser = F.browser () in
    F.location (answer browser "/oidc/callback" ~state:(ask browser "/oidc") ~who)
  in
  let before = keys ada in
  Hunt_unit.check "somebody else's" (says ~domains:[ "acme.test" ] "ada@example.com" = Some "/error");
  Hunt_unit.check "nor if nobody has said for whom it speaks" (says "ada@example.com" = Some "/error" && says "bob@acme.test" = Some "/error");
  Hunt_unit.check "nothing is added to it" (keys ada = before && keys bob = before);
  Hunt_unit.check "one of theirs" (says ~domains:[ "acme.test" ] "bob@acme.test" = Some "/home" && keys bob = before + 1)

let%test "after a sign-in with a provider one gets to an address of this site, and to no other" =
  let a = test_accounts () in
  let ask, answer = providers_ a in
  let gets_to wanted =
    let browser = F.browser () in
    let state = ask browser "/oauth" ~query:("redirect=" ^ H.percent_encode wanted) in
    F.location (answer browser "/oauth/callback" ~state ~who:"ada")
  in
  gets_to "/orders?open=1" = Some "/orders?open=1"
  && gets_to "https://evil.example/" = Some "/home"
  && gets_to "//evil.example/" = Some "/home"

let%test_unit "a browser keeps the last few of its questions" =
  let a = test_accounts () in
  let ask, answer = providers_ a in
  let browser = F.browser () in
  let states = List.init 6 (fun _ -> ask browser "/oauth") in
  let taken state = F.location (answer browser "/oauth/callback" ~state ~who:"ada") = Some "/home" in
  Hunt_unit.check_eq "which are taken" ~expected:[ false; true; true; true; true; true ] ~got:(List.map taken states)

let saml_authorize_paw t ?(redirect_param = "redirect") ?signing_key ~path ~error connection () =
  Paw.Route.get path (fun c ->
      let saml = Saml.make ~challenge:(challenge_service t ()) in
      let redirect = safe_next (Conn.param c redirect_param) in
      match Saml.issue_request saml ?user_id:(signed_in_now t c) ?redirect connection with
      | Error _ -> Conn.redirect c error
      | Ok request -> (
        let ask = ask t c ~same_site:Cookie.None_ request.relay_state in
        match signing_key with
        | None -> ask (Saml.redirect_url request)
        | Some signing_key -> (
          match Saml.signed_redirect_url request ~signing_key with
          | Ok url -> ask url
          | Error _ -> Conn.redirect c error)))

(* This answer is a form that the page of the provider posts. A browser sends no cookie with that but one that is meant for it
   ([SameSite=None]), and that one only exists over https. *)
let saml_callback_paw t ?role_map ~path ~success ~error connection ~trusted_keys () =
  Paw.Route.post path (fun c ->
      let saml = Saml.make ~challenge:(challenge_service t ()) in
      match (Conn.param c "RelayState", Conn.param c "SAMLResponse") with
      | Some relay_state, Some _ when Conn.over_https c && not (has_asked t c (Challenge.token_of_string relay_state)) ->
        Conn.redirect c error
      | Some relay_state, Some saml_response -> (
        match
          Saml.consume_response saml connection ~trusted_keys
            ~relay_state:(Challenge.token_of_string relay_state) ~saml_response
        with
        | Error _ -> Conn.redirect c error
        | Ok principal -> (
          match login_with_saml t ?current_user_id:(signed_in_now t c) principal with
          | Error _ -> Conn.redirect c error
          | Ok login ->
            apply_role_map t role_map principal login.user.id;
            Conn.redirect (set_login_cookie t c login.token) success))
      | _ -> Conn.redirect c error)

let%test_unit "an answer over SAML is only looked at from the browser that has asked, where https lets that be said" =
  let store = Accounts_store.memory_store () in
  let looks = ref 0 in
  let challenges = { store.challenges with find = (fun id -> incr looks; store.challenges.find id) } in
  let a = make ~secret:"accounts-test-secret" ~store:{ store with challenges } ~password_hasher:F.hasher () in
  let connection = F.saml_connection () in
  let app =
    Paw.seq
      [ saml_authorize_paw a connection ~path:"/saml" ~error:"/error" ();
        saml_callback_paw a connection ~trusted_keys:[] ~path:"/saml/acs" ~success:"/" ~error:"/error" () ]
  in
  let asked = Paw.run app (H.make_request ~scheme:"https" ~meth:H.GET ~path:"/saml" ()) in
  let cookie = Option.get (Paw.Headers.get asked.H.headers "set-cookie") in
  Hunt_unit.check "a cookie that comes along when another site posts a form" (Hunt_unit.contains cookie "SameSite=None" && Hunt_unit.contains cookie "Secure");
  let state = Option.get (F.query_param (Option.get (F.location asked)) "RelayState") in
  let looked_at scheme cookies =
    let headers = ("content-type", "application/x-www-form-urlencoded") :: List.map (fun c -> ("cookie", c)) cookies in
    looks := 0;
    ignore (Paw.run app (H.make_request ~scheme ~meth:H.POST ~path:"/saml/acs" ~headers ~body:("RelayState=" ^ H.percent_encode state ^ "&SAMLResponse=x") ()));
    !looks > 0
  in
  Hunt_unit.check "not from another one" (not (looked_at "https" []));
  Hunt_unit.check "from that one" (looked_at "https" [ F.cookie_of cookie ]);
  Hunt_unit.check "there is no such cookie without https" (looked_at "http" [])

let%test "saml route helper rejects malformed ACS callback by redirecting to error" =
  let a = test_accounts () in
  let connection =
    match
      Saml.connection ~id:"corp" ~issuer:"https://idp.test" ~sso_url:"https://idp.test/sso"
        ~entity_id:"https://app.test/sp" ~acs_url:"https://app.test/saml/acs" ()
    with
    | Ok connection -> connection
    | Error e -> failwith (Saml.string_of_error e)
  in
  let app = saml_callback_paw a connection ~trusted_keys:[] ~path:"/saml/acs" ~success:"/" ~error:"/saml/error" () in
  let r = Paw.run app (F.post_form "/saml/acs" "RelayState=x&SAMLResponse=y") in
  r.H.status = 303 && F.location r = Some "/saml/error"
