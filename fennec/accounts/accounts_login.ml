(* accounts_login.ml — login orchestration: issuing + recording a session (issue_session /
   record_session / finish_login), the MFA step-up branch (has_active_mfa / login_step_up /
   complete_login_unless_mfa / complete_login_step_up), the account-enumeration timing guard, the
   whole login_with_* family (password / strategy / external identity / email link+OTP / OIDC /
   SAML / passkey / token resume) with their MFA-aware completions, the reset/enroll/verify
   session completions, the OAuth-over-DDP credential handoff, the passkey ceremony API, and
   cookie/logout/verify_token/active-session management. Sits on Accounts_lifecycle. Carved
   verbatim from accounts_base.ml. *)

open Accounts_types
open Accounts_secrets
open Accounts_identity_bridge
open Accounts_runtime
open Accounts_request
open Accounts_lifecycle

(* The next token of the session that it [renews], or the first one of a new session. *)
let issue_session t ?(factors = []) ?renews ~strategy (u : user) =
  let iat = now () in
  let sid = match renews with Some (old : session_info) -> old.session_id | None -> random_id () in
  { uid = u.id; sid; iat; exp = iat +. t.lifetime; auth_epoch = u.auth_epoch; strategy; factors }

(* Persist the token row (only the SHA-256 of the token is stored), so a later [token_live] / [list_sessions] / [revoke_session] can
   find it. What has expired goes on this occasion: every page that is opened renews a session, and nobody else would clear up. *)
let record_session t ?renews (s : session) token =
  let created_at, strategy = match renews with Some (old : session_info) -> (old.created_at, old.strategy) | None -> (s.iat, s.strategy) in
  ignore (t.store.tokens.gc_expired ~now:s.iat);
  t.store.tokens.record ~hashed:(sha256_hex token)
    { session_id = s.sid; user_id = s.uid; created_at; expires_at = s.exp; last_active_at = s.iat; strategy }

(* Whatever ends the sessions of an account changes the account first and takes their rows away then. So whoever has written a row and
   finds the account as it was has one that will be taken away like the others. If it is another account by now, the row may have come
   too late for that. *)
let is_as_it_was t (u : user) =
  match t.store.users.find_user_by_id u.id with
  | Ok (Some now) -> now.auth_epoch = u.auth_epoch && user_can_login now.status
  | Ok None | Error _ -> false

let finish_login t ?factors ?renews ~strategy (u : user) =
  if not (user_can_login u.status) then (
    observe_login_failure t { strategy; user = Some u; allowed = false; reason = Some "account_inactive" };
    Error (Login_rejected "Account is not active"))
  else if t.config.require_verified_email && not (List.exists (fun e -> e.verified) u.emails) then (
    observe_login_failure t { strategy; user = Some u; allowed = false; reason = Some "email_not_verified" };
    Error (Login_rejected "Email not verified"))
  else
  let attempt = { strategy; user = Some u; allowed = true; reason = None } in
  match run_login_hooks t attempt with
  | Error (Login_rejected reason as e) ->
    observe_login_failure t { attempt with allowed = false; reason = Some reason };
    record_audit ?mechanism:(mechanism_of_strategy strategy) t Audit.Login_failure Audit.Anonymous
      (Audit.Failure reason);
    Error e
  | Error _ as e -> e
  | Ok () ->
    let s = issue_session t ?factors ?renews ~strategy u in
    let token = sign t s in
    (* Fail-closed: a login that cannot persist its session record is not a durable login. Stricter
       than [append_audit]'s best-effort, because the token row is the security source of truth. *)
    (match record_session t ?renews s token with
    | Error _ as e -> e
    | Ok () when not (is_as_it_was t u) ->
      ignore (t.store.tokens.revoke ~sid:s.sid);
      observe_login_failure t { attempt with allowed = false; reason = Some "account_changed" };
      Error (Login_rejected "The account was changed a moment ago, sign in again")
    | Ok () ->
      observe_login t u;
      record_audit ~target_user_id:u.id ?mechanism:(mechanism_of_strategy strategy) t
        (login_audit_kind strategy) (Audit.User u.id) Audit.Success;
      Ok (u, token))

(* the session for an account the app just created — the password was hashed once, on create; hashing it
   again to "log in" would double the signup's cost for nothing *)
let login_new_user t (u : user) = finish_login t ~strategy:"password" u

let login_step_up t ~strategy (user : user) =
  match Mfa.requirement Mfa.Multi_factor with
  | Error e -> Error (Login_rejected (Mfa.string_of_error e))
  | Ok requirement -> (
    let mfa = Mfa.make ~secret:(signing_secret t ^ "\000accounts-mfa") ~challenge:(challenge_service t ()) in
    let data = [ ("strategy", Bson.String strategy); ("epoch", Bson.Int user.auth_epoch) ] in
    match Mfa.issue_step_up mfa ~data ~user_id:user.id requirement with
    | Error e -> Error (Login_rejected (Mfa.string_of_error e))
    | Ok step_up -> Ok { user; step_up })

let complete_login_unless_mfa t ~strategy user =
  if has_active_mfa t user then Result.map (fun step_up -> Step_up_required step_up) (login_step_up t ~strategy user)
  else Result.map (fun (user, token) -> Complete_login (user, token)) (finish_login t ~strategy user)

(* Nobody is to find out here who has an account, neither from what a login says that fails nor from how long it takes. So where there
   is no password to compare with, the same work is done for nobody. The first time that is to make such a hash, which costs as much. *)
let compare_with_nobodys t (hasher : password_hasher) ~password =
  match Atomic.get t.nobodys_password with
  | Some hash -> ignore (hasher.verify ~password ~hash)
  | None -> Atomic.set t.nobodys_password (Some (hasher.hash ~password:"the password of nobody"))

(* The password is at hand now: a hash that took less work than one of today, or comes from elsewhere, is made anew. Whoever has
   changed the password in the meantime is not to lose the new one, so the hash is only replaced if it still is the one that fitted. *)
let renew_hash t (hasher : password_hasher) (u : user) ~password ~was =
  if not (hasher.is_current ~hash:was) then
    match t.store.users.renew_password_hash u.id ~was (hasher.hash ~password) with
    | Ok () -> ()
    | Error e -> Printf.eprintf "[accounts] the old hash of a password stays until the next sign-in: %s\n%!" (string_of_error e)

let login_with_password_completion t selector ~password =
  match t.password_hasher with
  | None -> Error Password_not_configured
  | Some hasher -> (
    let refuse ?user reason error =
      observe_login_failure t { strategy = "password"; user; allowed = false; reason = Some reason };
      record_audit ?target_user_id:(Option.map (fun (u : user) -> u.id) user) ~mechanism:Audit.Password t Audit.Login_failure Audit.Anonymous
        (Audit.Failure reason);
      Error (if t.config.ambiguous_error_messages then Invalid_password else error)
    in
    let with_its_hash = function None -> Ok None | Some (u : user) -> Result.map (fun hash -> Some (u, hash)) (t.store.users.password_hash u.id) in
    match Result.bind (find_by_selector t selector) with_its_hash with
    | Error _ as e -> e
    | Ok None -> compare_with_nobodys t hasher ~password; refuse "user_not_found" User_not_found
    | Ok (Some (u, None)) -> compare_with_nobodys t hasher ~password; refuse ~user:u "no_password" Password_not_configured
    | Ok (Some (u, Some hash)) when hasher.verify ~password ~hash ->
      let answer = complete_login_unless_mfa t ~strategy:"password" u in
      if Result.is_ok answer then renew_hash t hasher u ~password ~was:hash;
      answer
    | Ok (Some (u, Some _)) -> refuse ~user:u "invalid_password" Invalid_password)

let require_complete_login = function
  | Ok (Complete_login (user, token)) -> Ok (user, token)
  | Ok (Step_up_required _) -> Error (Login_rejected "MFA step-up required")
  | Error _ as e -> e

let login_with_password t selector ~password = require_complete_login (login_with_password_completion t selector ~password)

let login_with_strategy_completion t name ~credentials =
  match Hashtbl.find_opt t.strategies name with
  | None -> Error (Strategy_not_found name)
  | Some strategy -> (
    match strategy.login ~credentials with
    | Error _ as e -> e
    | Ok u -> (
      match t.store.users.find_user_by_id u.id with
      | Error _ as e -> e
      | Ok None -> Error User_not_found
      | Ok (Some u) -> complete_login_unless_mfa t ~strategy:name u))

let login_with_strategy t name ~credentials =
  require_complete_login (login_with_strategy_completion t name ~credentials)

let finish_identity_login_completion t ~strategy ~created ?linked user =
  Result.bind (complete_login_unless_mfa t ~strategy user) (function
    | Complete_login (user, token) -> Ok (Complete_identity_login { user; token; created; linked })
    | Step_up_required step_up -> Ok (Identity_step_up_required step_up))
let step_up_strategy state =
  match List.assoc_opt "strategy" state.Mfa.data with
  | Some (Bson.String strategy) when String.trim strategy <> "" -> strategy
  | _ -> "mfa"

let complete_login_step_up t token verification =
  let mfa = mfa_service t in
  Result.bind
    (Result.map_error mfa_enrollment_error (Mfa.consume_step_up mfa ~expected_user:verification.user_id token))
    (fun state ->
      let strategy = step_up_strategy state in
      if verification.user_id <> state.user_id then Error (Login_rejected "MFA verification user mismatch")
      else
        let assurance = verification.assurance in
        let factors = merge_mfa_factors [] assurance.Mfa.factors in
        let combined_factors =
          match factor_of_strategy strategy with
          | None -> factors
          | Some factor -> add_mfa_factor factors factor
        in
        let combined = Mfa.assurance ~now:(fun () -> assurance.authenticated_at) combined_factors in
        Result.bind (Result.map_error mfa_enrollment_error (Mfa.require state.requirement combined)) (fun () ->
            Result.bind (find_required_user t state.user_id) (fun user ->
                (* what the first factor has opened is over when the password is changed before the second one comes *)
                if List.assoc_opt "epoch" state.data = Some (Bson.Int user.auth_epoch) then finish_login t ~factors ~strategy user
                else Error (Login_rejected "The account was changed a moment ago, sign in again"))))

(* Between whoever has the password of somebody else and the account there is a code of six digits. So nobody gets to try one, or to use
   up the tries of others, who has not come past the first factor; and a wrong one counts for this sign-in, in the store, besides for the
   account ({!looking_at_a_code}). *)
let complete_login_step_up_code t token verify =
  let mfa = mfa_service t in
  Result.bind (Result.map_error mfa_enrollment_error (Mfa.pending_step_up mfa token)) (fun waiting ->
      match verify waiting.Mfa.user_id with
      | Ok verification -> complete_login_step_up t token verification
      | Error _ as e -> Mfa.wrong_answer mfa token; e)

let complete_login_step_up_totp t token ~totp_id ~code =
  complete_login_step_up_code t token (fun uid ->
      match t.store.mfa.Mfa.find totp_id with
      | Some enrollment when enrollment.user_id = uid -> verify_totp_factor t totp_id ~code
      | _ -> Error (Login_rejected "Not an authenticator of this account"))

let complete_login_step_up_backup t token ~code = complete_login_step_up_code t token (fun uid -> consume_backup_code t uid ~code)

let reset_password_completion t token ~password =
  Result.bind (reset_password_user t token ~password) (complete_login_unless_mfa t ~strategy:"resetPassword")

let reset_password t token ~password =
  Result.bind (reset_password_completion t token ~password) (function
    | Complete_login (user, token) -> Ok (user, token)
    | Step_up_required _ -> Error (Login_rejected "MFA step-up required"))
let enroll_account_completion t token ~password =
  Result.bind (enroll_account_user t token ~password) (complete_login_unless_mfa t ~strategy:"enrollAccount")

let enroll_account t token ~password =
  Result.bind (enroll_account_completion t token ~password) (function
    | Complete_login (user, token) -> Ok (user, token)
    | Step_up_required _ -> Error (Login_rejected "MFA step-up required"))

let verify_email_completion t token =
  Result.bind (verify_email t token) (complete_login_unless_mfa t ~strategy:"verifyEmail")

(* beforeExternalLogin veto (Meteor parity): every hook must return true for an external (OAuth/OIDC/SAML) login to proceed. *)
let before_external_login_allowed t ~strategy ~identity ~user =
  if List.for_all (fun h -> h ~strategy ~identity ~user) t.before_external_login_hooks then Ok ()
  else Error (Login_rejected "external login rejected by before_external_login hook")

(* a provider that has checked the address of an account says so, or whoever has come has shown it by what was mailed there *)
let note_address t (facts : external_identity) (user : user) =
  match facts.email with
  | Some address when facts.email_verified && not (has_proved user address) && List.exists (fun (e : email) -> normalize_email e.address = address) user.emails ->
    Result.value (add_email t ~verified:true user.id address) ~default:user
  | _ -> user

(* Whose account it is that somebody comes to from outside: the one that they are signed in with, the one that they have come to before, the
   one that has their address, or a new one. The hooks are asked once, before anything of an account changes. *)
let resolve_identity_login t ?identity_store ?current_user_id ?(allow_signup = false) ?(link_verified_email = false) ?(now = now) ~strategy
    (facts : external_identity) ~(finish : created:bool -> ?linked:Identity.link -> user -> (_, error) result) =
  let ( let* ) = Result.bind in
  let identity_store = Option.value identity_store ~default:t.store.identities in
  let allowed user = before_external_login_allowed t ~strategy ~identity:facts ~user in
  let link (user : user) =
    let at = now () in
    let verified_at = if facts.email_verified || Identity.usable_for_login facts.key then Some at else None in
    let* linked = attach_identity identity_store ?verified_at ~created_at:at ~user_id:user.id facts.key in
    let* user = t.store.users.update_user user.id (add_service facts.service) in
    Ok (linked, note_address t facts user)
  in
  let come_in user =
    let* linked, user = link user in
    finish ~created:false ?linked user
  in
  let sign_up () =
    if not allow_signup then Error User_not_found
    else
      let* user = create_user t ?username:facts.username ?email:facts.email ?profile:facts.profile () in
      let* linked, user = link user in
      let* () = allowed user in
      finish ~created:true ?linked user
  in
  let come_by address =
    let* holder = t.store.users.find_user_by_email address in
    match holder with
    | None -> sign_up ()
    | Some user when is_proved user && not (has_proved user address) ->
      (* somebody has typed it in who has another one that is theirs: they keep their account, and the address goes to its owner *)
      if not allow_signup then Error User_not_found
      else
        let* _ = remove_email t user.id address in
        let came_in = sign_up () in
        if Result.is_error came_in then ignore (add_email t user.id address);
        came_in
    | Some user ->
      let* () = allowed user in
      if is_proved user then come_in user
      else if has_active_mfa t user then finish ~created:false user
      else Result.bind (hand_over t user address) come_in
  in
  if String.trim strategy = "" then Error (Strategy_not_found strategy)
  else
    match (current_user_id, identity_store.Identity.find facts.key, facts.email) with
    | Some uid, _, _ ->
      let* user = find_required_user t uid in
      let* () = allowed user in
      come_in user
    | None, Some link, _ ->
      let* user = find_required_user t link.user_id in
      let* () = allowed user in
      finish ~created:false (note_address t facts user)
    | None, None, Some address when link_verified_email && facts.email_verified -> come_by address
    | None, None, _ -> sign_up ()

let login_with_identity_completion t ?identity_store ?current_user_id ?allow_signup ?link_verified_email ?now ~strategy facts =
  let finish ~created ?linked user = finish_identity_login_completion t ~strategy ~created ?linked user in
  resolve_identity_login t ?identity_store ?current_user_id ?allow_signup ?link_verified_email ?now ~strategy facts ~finish

let require_complete_identity_login = function
  | Ok (Complete_identity_login login) -> Ok login
  | Ok (Identity_step_up_required _) -> Error (Login_rejected "MFA step-up required")
  | Error _ as e -> e

let login_with_identity t ?identity_store ?current_user_id ?allow_signup ?link_verified_email ?now ~strategy
    facts =
  require_complete_identity_login
    (login_with_identity_completion t ?identity_store ?current_user_id ?allow_signup ?link_verified_email ?now
       ~strategy facts)

(* OAuth-over-DDP popup handshake (Meteor parity). A provider redirect lands on a popup callback that
   resolves the external identity to a user — running create/link/find and the beforeExternalLogin
   veto — but does NOT mint a session. The callback hands the opener SPA a single-use
   {credentialToken, credentialSecret} pair (backed by an [OAuth_credential] challenge); the SPA
   replays the pair through the [login {oauth}] DDP method, which mints the session at that point (and
   may still demand MFA step-up). Mirrors Meteor's pendingCredential: resolve at the callback, mint at
   the method — so no orphan login token is ever issued, and no secret is stored in the challenge. *)
let resolve_external_user t ?current_user_id ?(allow_signup = false) ?(link_verified_email = false) ~strategy
    facts =
  resolve_identity_login t ?current_user_id ~allow_signup ~link_verified_email ~strategy facts ~finish:(fun ~created:_ ?linked:_ user -> Ok user)

(* Issue the handoff. The challenge token's wire shape is "<id>.<secret>"; we surface the id as the
   public credentialToken and the secret as the credentialSecret, so an opener that only learns the
   token still cannot complete the login. Short TTL (the popup bounces in milliseconds) and a small
   attempt cap on top of the 32-byte secret. *)
let issue_oauth_credential t ~user_id ?provider () =
  let metadata =
    {
      Challenge.empty_metadata with
      user_id = Some user_id;
      data = (match provider with Some p -> [ ("provider", Bson.str p) ] | None -> []);
    }
  in
  match
    Challenge.create (challenge_service t ()) ~purpose:Challenge.OAuth_credential ~metadata ~ttl:300.
      ~max_attempts:5 ()
  with
  | Error e -> Error (Login_rejected (Challenge.string_of_error e))
  | Ok issued ->
    let full = Challenge.token_to_string issued.Challenge.token in
    let secret =
      match String.index_opt full '.' with
      | Some i -> String.sub full (i + 1) (String.length full - i - 1)
      | None -> full
    in
    Ok (issued.Challenge.record.Challenge.id, secret)

(* Consume the handoff: reassemble the challenge token, verify+expire it single-use, and return the
   bound user (plus the originating provider for the audit strategy label). *)
let consume_oauth_credential t ~credential_token ~credential_secret =
  let token = Challenge.token_of_string (credential_token ^ "." ^ credential_secret) in
  match Challenge.consume (challenge_service t ()) ~purpose:Challenge.OAuth_credential token with
  | Error e -> Error (Login_rejected (Challenge.string_of_error e))
  | Ok record -> (
    let md = record.Challenge.metadata in
    match md.Challenge.user_id with
    | None -> Error (Login_rejected "OAuth credential is missing its user binding")
    | Some user_id ->
      let provider =
        match List.assoc_opt "provider" md.Challenge.data with Some (Bson.String p) -> Some p | _ -> None
      in
      Ok (user_id, provider))

let email_identity_of_record record =
  match record.Challenge.metadata.email with
  | None -> Error (Login_rejected "Email challenge did not bind an email address")
  | Some email -> (
    match Email.normalize email with
    | Error e -> Error (email_error e)
    | Ok address -> Ok (email_identity address))

let login_with_email_record_completion t ?identity_store ?current_user_id ?allow_signup
    ?(link_verified_email = true) ?now ~strategy record =
  Result.bind (email_identity_of_record record) (fun facts ->
      login_with_identity_completion t ?identity_store ?current_user_id ?allow_signup ~link_verified_email ?now
        ~strategy facts)

let login_with_email_record t ?identity_store ?current_user_id ?allow_signup ?(link_verified_email = true)
    ?now ~strategy record =
  Result.bind (email_identity_of_record record) (fun facts ->
      login_with_identity t ?identity_store ?current_user_id ?allow_signup ~link_verified_email ?now ~strategy
        facts)

let login_with_email_link_completion t ?identity_store email ?expected ?current_user_id ?allow_signup
    ?(link_verified_email = true) ?now token =
  match Email.consume_login_link email ?expected token with
  | Error e -> Error (email_error e)
  | Ok record ->
    login_with_email_record_completion t ?identity_store ?current_user_id ?allow_signup ~link_verified_email
      ?now ~strategy:"email" record

let login_with_email_link t ?identity_store email ?expected ?current_user_id ?allow_signup
    ?(link_verified_email = true) ?now token =
  match Email.consume_login_link email ?expected token with
  | Error e -> Error (email_error e)
  | Ok record ->
    login_with_email_record t ?identity_store ?current_user_id ?allow_signup ~link_verified_email ?now
      ~strategy:"email" record

let login_with_email_otp_completion t ?identity_store email ?current_user_id ?allow_signup
    ?(link_verified_email = true) ?now ~token ~code () =
  match Email.consume_otp email ~token ~code with
  | Error e -> Error (email_error e)
  | Ok record ->
    login_with_email_record_completion t ?identity_store ?current_user_id ?allow_signup ~link_verified_email
      ?now ~strategy:"email_otp" record

let login_with_email_otp t ?identity_store email ?current_user_id ?allow_signup ?(link_verified_email = true)
    ?now ~token ~code () =
  match Email.consume_otp email ~token ~code with
  | Error e -> Error (email_error e)
  | Ok record ->
    login_with_email_record t ?identity_store ?current_user_id ?allow_signup ~link_verified_email ?now
      ~strategy:"email_otp" record

let login_with_oidc_completion t ?identity_store ?current_user_id ?allow_signup ?link_verified_email ?now
    principal =
  login_with_identity_completion t ?identity_store ?current_user_id ?allow_signup ?link_verified_email ?now
    ~strategy:"oidc" (oidc_identity principal)

let login_with_oidc t ?identity_store ?current_user_id ?allow_signup ?link_verified_email ?now principal =
  login_with_identity t ?identity_store ?current_user_id ?allow_signup ?link_verified_email ?now
    ~strategy:"oidc" (oidc_identity principal)

let login_with_saml_completion t ?identity_store ?current_user_id ?allow_signup ?link_verified_email ?now
    (principal : Saml.principal) =
  let allow_signup = match allow_signup with Some v -> v | None -> principal.allow_jit in
  login_with_identity_completion t ?identity_store ?current_user_id ~allow_signup ?link_verified_email ?now
    ~strategy:"saml" (saml_identity principal)

let login_with_saml t ?identity_store ?current_user_id ?allow_signup ?link_verified_email ?now
    (principal : Saml.principal) =
  let allow_signup = match allow_signup with Some v -> v | None -> principal.allow_jit in
  login_with_identity t ?identity_store ?current_user_id ~allow_signup ?link_verified_email ?now
    ~strategy:"saml" (saml_identity principal)

let login_with_passkey_completion t ?identity_store ?current_user_id ?allow_signup ?link_verified_email ?now
    assertion =
  Result.bind (passkey_identity assertion) (fun facts ->
      login_with_identity_completion t ?identity_store ?current_user_id ?allow_signup ?link_verified_email ?now
        ~strategy:"passkey" facts)

let login_with_passkey t ?identity_store ?current_user_id ?allow_signup ?link_verified_email ?now assertion =
  Result.bind (passkey_identity assertion) (fun facts ->
      login_with_identity t ?identity_store ?current_user_id ?allow_signup ?link_verified_email ?now
        ~strategy:"passkey" facts)

let register_passkey_credential t credential =
  Result.bind (find_required_user t credential.Passkey.user_id) (fun _ ->
      Result.bind
        (Result.map_error (fun e -> Store_error e) (t.store.passkeys.Passkey.insert credential))
        (fun () ->
          match Passkey.identity credential with
          | Error e -> Error (Login_rejected (Passkey.string_of_error e))
          | Ok key -> (
            match
              attach_identity t.store.identities ~verified_at:credential.created_at
                ~created_at:credential.created_at ~user_id:credential.user_id key
            with
            | Error _ as e -> e
            | Ok (Some link) ->
              record_audit ~target_user_id:credential.user_id ~mechanism:Audit.Passkey t
                Audit.Passkey_registration (Audit.User credential.user_id) Audit.Success;
              Ok link
            | Ok None -> Error (Store_error "Passkey identity was not linked"))))

let keep_passkey_use t (assertion : Passkey.assertion) =
  match t.store.passkeys.Passkey.update assertion.credential.id (Passkey.used assertion) with
  | Ok (Some _) -> Ok ()
  | Ok None -> Error (Login_rejected (Passkey.string_of_error Passkey.Counter_rollback))
  | Error why -> Error (Store_error why)

let login_with_passkey_assertion_completion t ?identity_store ?current_user_id ?allow_signup ?link_verified_email
    ?now assertion =
  Result.bind (keep_passkey_use t assertion)
    (fun () ->
      login_with_passkey_completion t ?identity_store ?current_user_id ?allow_signup ?link_verified_email ?now
        assertion)

let login_with_passkey_assertion t ?identity_store ?current_user_id ?allow_signup ?link_verified_email ?now
    assertion =
  require_complete_identity_login
    (login_with_passkey_assertion_completion t ?identity_store ?current_user_id ?allow_signup
       ?link_verified_email ?now assertion)

(* How long a rotated-away resume token keeps working. The tabs of one browser share ONE stored token
   and resume CONCURRENTLY (every page load, every reconnect): with an instant revoke, the first tab's
   rotation turned each sibling's resume into "Invalid login token" — open two tabs, one is logged
   out. Within the window a sibling's resume still succeeds (minting its own successor); after it the
   old token is dead, so a leaked token's reuse window stays tiny. *)
let resume_grace = 60.

let login_with_token t token =
  match verify_session t token with
  | Error _ as e -> e
  | Ok s -> (
    (* The presented resume token must still have a live row (gate revocation/early-expiry), then we
       mint + record the replacement and ROTATE: the old token's row is retired after {!resume_grace}.
       Record-before-retire = fail-open on a crash (the user stays logged in via the new token rather than
       losing both). A row that is gone by then was revoked meanwhile, and the session with it. *)
    match Result.bind (token_live t s token) (fun live -> Result.map (fun u -> (live, u)) (t.store.users.find_user_by_id s.uid)) with
    | Error _ as e -> e
    | Ok (_, None) -> Error User_not_found
    | Ok (_, Some u) when u.auth_epoch <> s.auth_epoch -> Error Invalid_token
    | Ok (live, Some u) ->
      Result.bind (finish_login t ~renews:live ~strategy:"resume" u) (fun renewed ->
          match t.store.tokens.shorten ~hashed:(sha256_hex token) ~until:(now () +. resume_grace) with
          | Ok false ->
            ignore (t.store.tokens.revoke ~sid:s.sid);
            Error Invalid_token
          | Ok true | Error _ -> Ok renewed))

let set_login_cookie t c ?(same_site = Cookie.Lax) ?(http_only = true) ?secure token =
  (* Secure-by-default on HTTPS, exactly as the Session middleware — so the login cookie can't leak over
     plaintext http. Caller can still force it with ~secure. *)
  let secure = match secure with Some b -> b | None -> Conn.over_https c in
  Conn.set_cookie c t.cookie token ~path:t.path ~max_age:(int_of_float t.lifetime) ~secure ~http_only
    ~same_site

(* somebody signs out: the session with all of its tokens is over (best-effort), if it is known which one that is *)
let end_session t ~user_id ~sid =
  observe_logout t user_id;
  Option.iter
    (fun uid -> record_audit ~target_user_id:uid ~mechanism:Audit.Token t Audit.Logout (Audit.User uid) Audit.Success)
    user_id;
  Option.iter (fun sid -> ignore (t.store.tokens.revoke ~sid)) sid

let logout t c =
  (* the session is there only when [paw] ran upstream and accepted the cookie, which is cleared regardless *)
  end_session t ~user_id:(user_id c) ~sid:(Option.map (fun (s : session) -> s.sid) (Option.join (Conn.get c session_key)));
  Conn.assign (Conn.assign (Conn.delete_cookie c ~path:t.path t.cookie) user_id_key None) session_key None

(* Bump the epoch (invalidates every signed session, current included, on the gated paths) AND prune
   all of the user's now-dead token rows so the active-sessions list reflects reality. *)
let logout_other_clients t uid =
  Result.bind (t.store.users.bump_auth_epoch uid) (fun _ ->
      Result.map (fun _ -> ()) (t.store.tokens.revoke_user uid ()))

let logout_other_clients_and_refresh t uid =
  Result.bind (t.store.users.bump_auth_epoch uid) (fun _ ->
      Result.bind (find_required_user t uid) (fun user ->
          Result.bind (finish_login t ~strategy:"resume" user) (fun (user, token) ->
              (* finish_login recorded the replacement row; prune every OTHER row for this user, keeping
                 the just-issued session so the refreshed client stays in the active-sessions list. *)
              let keep = match verify_session t token with Ok s -> Some s.sid | Error _ -> None in
              ignore (t.store.tokens.revoke_user uid ?keep ());
              Ok (user, token))))

let verify_token t token =
  match Result.bind (verify_session t token) (checked_session t) with
  | Error _ as e -> e
  | Ok s -> (
    (* [verify_token] is a token-presentation path (DDP resume validation, API bearer), so the
       revocation gate is UNCONDITIONAL here — independent of [validate_every_request]. *)
    match token_live t s token with
    | Error _ as e -> e
    | Ok _ ->
      ignore (t.store.tokens.touch ~hashed:(sha256_hex token) ~now:(now ()));
      Ok s.uid)

(* List a user's live (non-revoked, non-expired) sessions for an "active sessions" UI. One that was just renewed has two tokens: the
   one that lives longer speaks for it. *)
let list_sessions t uid =
  let longest tokens (i : session_info) =
    match List.find_opt (fun (other : session_info) -> other.session_id = i.session_id) tokens with
    | Some other when other.expires_at >= i.expires_at -> tokens
    | _ -> i :: List.filter (fun (other : session_info) -> other.session_id <> i.session_id) tokens
  in
  let active_last (a : session_info) (b : session_info) = compare b.last_active_at a.last_active_at in
  Result.map
    (fun tokens -> List.sort active_last (List.fold_left longest [] tokens))
    (t.store.tokens.list_for_user uid ~now:(now ()))

(* Revoke one specific session by its [session_id], scoped to its owner (a user cannot revoke another
   user's session by guessing an id). Returns [true] when a live session was found and removed. No
   epoch bump — this is the per-device revocation the epoch could never do. *)
let revoke_session t ~user_id ~session_id =
  match t.store.tokens.list_for_user user_id ~now:(now ()) with
  | Error _ as e -> e
  | Ok sessions ->
    if List.exists (fun (s : session_info) -> s.session_id = session_id) sessions then
      t.store.tokens.revoke ~sid:session_id
    else Ok false

(* Revoke all of a user's sessions except [keep] (e.g. "log out my other devices" from the current
   session). Returns the number of sessions removed. *)
let revoke_other_sessions t ~user_id ~keep = t.store.tokens.revoke_user user_id ~keep ()
(* The browser WebAuthn wire shapes now live in {!Accounts_passkey} (their protocol owner); the engine
   builds the typed ceremony and renders/parses through the feature, mapping a malformed response to the
   engine's stable [Login_rejected] error. *)
let begin_passkey_registration t relying_party (user : Passkey.user) =
  let passkey = Passkey.make ~challenge:(challenge_service t ()) in
  Result.map_error (fun e -> Login_rejected (Passkey.string_of_error e))
    (Passkey.begin_registration passkey relying_party user
       ~registered:(List.map (fun (c : Passkey.credential) -> c.id) (t.store.passkeys.Passkey.list ~user_id:user.id ())))
  |> Result.map (fun registration ->
         { registration; json = Passkey.registration_options_json registration })

let passkey_registration_response_of_json json =
  match Passkey.registration_response_of_json json with
  | Some response -> Ok response
  | None -> Error (Login_rejected "Malformed passkey registration response")

let passkey_assertion_response_of_json json =
  match Passkey.assertion_response_of_json json with
  | Some response -> Ok response
  | None -> Error (Login_rejected "Malformed passkey assertion response")

let finish_passkey_registration t relying_party ~user_id ~token json =
  Result.bind (passkey_registration_response_of_json json) (fun response ->
      let passkey = Passkey.make ~challenge:(challenge_service t ()) in
      Result.bind
        (Result.map_error (fun e -> Login_rejected (Passkey.string_of_error e))
           (Passkey.finish_registration passkey relying_party response ~token ~user_id))
        (fun credential ->
          Result.map
            (fun link -> { credential; link })
            (register_passkey_credential t credential)))

let begin_passkey_assertion t ?user_id ?allowed_credentials relying_party =
  let passkey = Passkey.make ~challenge:(challenge_service t ()) in
  Result.map_error (fun e -> Login_rejected (Passkey.string_of_error e))
    (Passkey.begin_assertion passkey ?user_id ?allowed_credentials relying_party)
  |> Result.map (fun assertion -> { assertion; json = Passkey.assertion_options_json assertion })

(* The link says whose a passkey is, as with every other way to sign in: one that was taken out of its account is nobody's *)
let linked_passkey t id =
  let ( let* ) = Option.bind in
  let* credential = t.store.passkeys.Passkey.find id in
  let* key = Result.to_option (Passkey.identity credential) in
  let* link = t.store.identities.Identity.find key in
  Some { credential with user_id = link.user_id }

let finish_passkey_assertion_verified t relying_party ~token json =
  Result.bind (passkey_assertion_response_of_json json) (fun response ->
      match linked_passkey t response.Passkey.id with
      | None -> Error User_not_found
      | Some credential ->
        let passkey = Passkey.make ~challenge:(challenge_service t ()) in
        Result.map_error
          (fun e -> Login_rejected (Passkey.string_of_error e))
          (Passkey.finish_assertion passkey relying_party credential response ~token))

let verify_passkey_factor t relying_party ~token json =
  Result.bind (finish_passkey_assertion_verified t relying_party ~token json) (fun assertion ->
      Result.bind (keep_passkey_use t assertion)
        (fun () ->
          record_audit ~target_user_id:assertion.credential.user_id ~mechanism:Audit.Passkey t
            Audit.Mfa_step_up (Audit.User assertion.credential.user_id) Audit.Success
            ~metadata:[ ("factor", "passkey") ];
          Ok { user_id = assertion.credential.user_id; assurance = Mfa.assurance [ Mfa.Passkey ] }))

let finish_passkey_assertion_completion t ?current_user_id ?allow_signup ?link_verified_email relying_party
    ~token json =
  Result.bind (finish_passkey_assertion_verified t relying_party ~token json) (fun assertion ->
      login_with_passkey_assertion_completion t ?current_user_id ?allow_signup ?link_verified_email assertion)

let finish_passkey_assertion t ?current_user_id ?allow_signup ?link_verified_email relying_party ~token json =
  require_complete_identity_login
    (finish_passkey_assertion_completion t ?current_user_id ?allow_signup ?link_verified_email relying_party
       ~token json)
