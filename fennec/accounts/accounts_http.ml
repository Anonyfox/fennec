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

let enrollment_paw t ?(token_param = "token") ?(password_param = "password") ?mfa_required ~path ~success
    ~error () =
  Paw.Route.post path (fun c ->
      match (Conn.param c token_param, Conn.param c password_param) with
      | Some token, Some password ->
        redirect_login_completion t c ?mfa_required ~success ~error
          (enroll_account_completion t (Challenge.token_of_string token) ~password)
      | _ -> Conn.redirect c error)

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

let email_verification_paw t ?(token_param = "token") ?mfa_required ~path ~success ~error () =
  Paw.Route.get path (fun c ->
      match Conn.param c token_param with
      | None -> Conn.redirect c error
      | Some token -> (
        match verify_email_completion t (Challenge.token_of_string token) with
        | result -> redirect_login_completion t c ?mfa_required ~success ~error result))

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

let mfa_backup_code_paw t ?(mfa_token_param = "mfaToken") ?(code_param = "code") ~path ~success ~error () =
  step_up_code_paw t ~mfa_token_param ~code_param ~path ~success ~error (fun _ token ~code -> complete_login_step_up_backup t token ~code)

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

let doc_get_string d k = match Bson.get d k with Some (Bson.String s) -> Some s | _ -> None
let doc_get_doc d k = match Bson.get d k with Some (Bson.Document _ as d) -> Some d | _ -> None

let doc_get_float d k = match Bson.get d k with Some v -> Bson.as_float v | _ -> None
let doc_get_int d k = Bson.get_int d k
let doc_get_bool d k = Bson.get_bool d k
let doc_get_list d k = Bson.get_list d k

let opt_float = function Some v -> Bson.as_float v | _ -> None

let id_selector id = Bson.doc [ ("_id", Bson.str id) ]
let set_doc fields = Bson.doc [ ("$set", Bson.doc fields) ]
