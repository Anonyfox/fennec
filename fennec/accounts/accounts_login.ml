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
module%fixture F = Accounts_fixtures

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
    { session_id = s.sid; user_id = s.uid; created_at; expires_at = s.exp; last_active_at = s.iat; strategy; kept_epoch = None }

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

let%test "custom strategy cannot issue a token for a missing user" =
  let a = test_accounts () in
  let missing =
    {
      id = "missing";
      username = Some "missing";
      emails = [];
      roles = [];
      profile = None;
      services = [];
      created_at = 0.;
      updated_at = 0.;
      auth_epoch = 0;
      status = Active;
    }
  in
  register_strategy a { name = "stale"; login = (fun ~credentials:_ -> Ok missing) };
  login_with_strategy a "stale" ~credentials:Bson.Null = Error User_not_found

let login_with_password t selector ~password = require_complete_login (login_with_password_completion t selector ~password)

(* C1 regression guard: after switching the unified store from full-collection scans to indexed lookups on
   the lowercased shadow fields, login must still be case-insensitive by BOTH email and username, the display
   username must stay case-preserving, and case-variant duplicates must still be rejected. Exercises the
   built indexes (ensure_indexes) on the minimongo-backed Collection_store — the same code path Burrow/mongod
   take. *)
let%test "unified store: case-insensitive email + username login via the indexed shadow fields" =
  let store = Accounts_store.Store.minimongo () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:F.hasher () in
  Accounts_store.Store.ensure_indexes store;
  match create_user a ~username:"Ada" ~email:"ADA@Example.com" ~password:"pw" () with
  | Error _ -> false
  | Ok user ->
    (* display case preserved; email stored normalized *)
    user.username = Some "Ada"
    && List.exists (fun e -> e.address = "ada@example.com") user.emails
    (* login resolves regardless of the case the caller types, by email AND username *)
    && Result.is_ok (login_with_password a (By_email "ada@example.com") ~password:"pw")
    && Result.is_ok (login_with_password a (By_email "ADA@EXAMPLE.COM") ~password:"pw")
    && Result.is_ok (login_with_password a (By_username "ada") ~password:"pw")
    && Result.is_ok (login_with_password a (By_username "ADA") ~password:"pw")
    (* the indexed lookup resolves to the very same user the id lookup does *)
    && (match find_by_selector a (By_email "aDa@example.COM") with Ok (Some u) -> u.id = user.id | _ -> false)
    && (match find_by_selector a (By_username "aDa") with Ok (Some u) -> u.id = user.id | _ -> false)
    (* a case-variant of an existing email / username is rejected — case-insensitive uniqueness *)
    && (match create_user a ~email:"ada@EXAMPLE.com" () with Error (Duplicate_email _) -> true | _ -> false)
    && (match create_user a ~username:"ADA" () with Error (Duplicate_username _) -> true | _ -> false)

let%test "login_with_password_completion branches before issuing a token when MFA is active" =
  let store = Accounts_store.memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:F.hasher () in
  match create_user a ~username:"ada" ~password:"pw" () with
  | Error _ -> false
  | Ok u ->
    ignore (store.mfa.Mfa.upsert (F.active_totp u.id));
    (match login_with_password_completion a (By_username "ada") ~password:"pw" with
    | Ok (Step_up_required step_up) ->
      step_up.user.id = u.id
      && step_up.step_up.user_id = u.id
      && step_up.step_up.requirement.Mfa.level = Mfa.Multi_factor
    | _ -> false)
    && login_with_password a (By_username "ada") ~password:"pw"
       = Error (Login_rejected "MFA step-up required")

let%test "wrong password is rejected" =
  let a = test_accounts () in
  let _ = create_user a ~username:"ada" ~password:"pw" () in
  match login_with_password a (By_username "ada") ~password:"bad" with Error Invalid_password -> true | _ -> false

let%test "restore_user re-enables login after a lifecycle block" =
  let a = test_accounts () in
  match create_user a ~username:"ada" ~password:"pw" () with
  | Error _ -> false
  | Ok u ->
    Result.is_ok (disable_user a u.id)
    && login_with_password a (By_username "ada") ~password:"pw"
       = Error (Login_rejected "Account is not active")
    && (match restore_user a u.id with Ok user -> user.status = Active | Error _ -> false)
    && Result.is_ok (login_with_password a (By_username "ada") ~password:"pw")

let%test "a login that fails says and costs the same, whether there is such an account, or one without a password, or none" =
  let work = ref 0 in
  let hasher =
    let hash ~password = incr work; F.hasher.hash ~password and verify ~password ~hash = incr work; F.hasher.verify ~password ~hash in
    { F.hasher with hash; verify }
  in
  let a = make ~secret:"accounts-test-secret" ~store:(Accounts_store.memory_store ()) ~password_hasher:hasher () in
  let made = List.map Result.is_ok [ create_user a ~email:"ada@example.com" ~password:"pw" (); create_user a ~email:"grace@example.com" () ] in
  let reasons = ref [] in
  on_login_failure a (fun attempt -> reasons := Option.get attempt.reason :: !reasons);
  let tried name =
    let before = !work in
    let answer = login_with_password a (By_email (name ^ "@example.com")) ~password:"wrong" in
    (answer, !work - before)
  in
  let names = [ "nobody"; "ada"; "grace"; "nobody"; "ada"; "grace" ] in
  made = [ true; true ]
  && List.for_all (fun name -> tried name = (Error Invalid_password, 1)) names
  (* who runs the server can tell them apart *)
  && List.rev !reasons = List.map (function "nobody" -> "user_not_found" | "ada" -> "invalid_password" | _ -> "no_password") names

let%test_unit "a sign-in makes an old hash anew, and leaves a password alone that was changed meanwhile" =
  let on (store_name, store) =
    let check what ok = Hunt_unit.check (store_name ^ ": " ^ what) ok in
    let hasher iterations = password_hasher ~iterations () in
    let accounts password_hasher = make ~secret:"accounts-test-secret" ~store ~password_hasher () in
    let signs_in a password = Result.is_ok (login_with_password a (By_username "ada") ~password) in
    let u = Result.get_ok (create_user (accounts (hasher 2)) ~username:"ada" ~password:"pw" ()) in
    let hash () = Option.get (Result.get_ok (store.users.password_hash u.id)) in
    let rounds () = List.nth (String.split_on_char '$' (hash ())) 1 in
    let a = accounts (hasher 3) in
    check "a sign-in that fails changes nothing" ((not (signs_in a "wrong")) && rounds () = "2");
    check "one that succeeds makes the hash anew" (signs_in a "pw" && rounds () = "3");
    let made = hash () in
    check "the next one goes by it and leaves it" (signs_in a "pw" && hash () = made);
    check "nobody is signed out by it" (Result.map (Option.map (fun (u : user) -> u.auth_epoch)) (store.users.find_user_by_id u.id) = Ok (Some 0));
    let later = hasher 4 in
    let changed_meanwhile ~password = ignore (set_password a u.id ~password:"new"); later.hash ~password in
    check "the old password is still right when the sign-in begins" (signs_in (accounts { later with hash = changed_meanwhile }) "pw");
    check "the new one is the only one afterwards" (signs_in a "new" && not (signs_in a "pw"))
  in
  List.iter on [ ("in memory", Accounts_store.memory_store ()); ("in a database", Accounts_store.Store.minimongo ()) ]

let%test "on_login_failure fires (allowed=false, tagged reason) on unknown account + wrong password, not on success" =
  let seen = ref [] in
  let a = make ~secret:"accounts-test-secret" ~store:(Accounts_store.memory_store ()) ~password_hasher:F.hasher () in
  on_login_failure a (fun attempt -> if not attempt.allowed then seen := Option.value attempt.reason ~default:"?" :: !seen);
  let _ = create_user a ~username:"ada" ~email:"ada@example.com" ~password:"pw" () in
  let _ = login_with_password a (By_email "nobody@example.com") ~password:"x" in (* user_not_found *)
  let _ = login_with_password a (By_email "ada@example.com") ~password:"wrong" in (* invalid_password *)
  let _ = login_with_password a (By_email "ada@example.com") ~password:"pw" in (* success ⇒ must NOT fire *)
  !seen = [ "invalid_password"; "user_not_found" ]

let%test "configure require_verified_email blocks login until an email is verified (mutable policy)" =
  let a = make ~secret:"accounts-test-secret-cfg" ~store:(Accounts_store.memory_store ()) ~password_hasher:F.hasher () in
  let _ = create_user a ~username:"ada" ~email:"ada@example.com" ~password:"pw" () in
  let ok_default = Result.is_ok (login_with_password a (By_username "ada") ~password:"pw") in
  configure a { default_config with require_verified_email = true };
  (* the email is still unverified, so the stricter policy now rejects the same credentials *)
  let blocked_strict =
    match login_with_password a (By_username "ada") ~password:"pw" with Error (Login_rejected _) -> true | _ -> false
  in
  ok_default && blocked_strict

let%test "config.ambiguous_error_messages makes unknown-account indistinguishable from wrong-password" =
  let a =
    make ~secret:"accounts-test-secret-amb" ~store:(Accounts_store.memory_store ()) ~password_hasher:F.hasher
      ~config:{ default_config with ambiguous_error_messages = true } ()
  in
  let _ = create_user a ~username:"ada" ~email:"ada@example.com" ~password:"pw" () in
  (* both the missing account and the wrong password return the SAME error — no enumeration via the value *)
  login_with_password a (By_email "nobody@example.com") ~password:"x" = Error Invalid_password
  && login_with_password a (By_email "ada@example.com") ~password:"wrong" = Error Invalid_password

let%test "paw assigns auth_context from signed login cookie" =
  let a = test_accounts () in
  match create_user a ~username:"ada" ~password:"pw" () with
  | Error _ -> false
  | Ok u -> (
    match login_with_password a (By_username "ada") ~password:"pw" with
    | Error _ -> false
    | Ok (_, token) ->
      let c = paw a () (Conn.make (F.get ~headers:[ ("Cookie", a.cookie ^ "=" ^ token) ] "/")) in
      match auth_context c with
      | None -> false
      | Some ctx ->
        ctx.user_id = u.id
        && ctx.session_id <> ""
        && ctx.strategy = "password"
        && ctx.auth_epoch = u.auth_epoch
        && ctx.issued_at > 0.
        && ctx.expires_at > ctx.issued_at)

let%test "paw derives built-in MFA assurance from the login strategy" =
  let a = test_accounts () in
  match create_user a ~username:"ada" ~password:"pw" () with
  | Error _ -> false
  | Ok _ -> (
    match login_with_password a (By_username "ada") ~password:"pw" with
    | Error _ -> false
    | Ok (_, token) ->
      let c = paw a () (Conn.make (F.get ~headers:[ ("Cookie", a.cookie ^ "=" ^ token) ] "/")) in
      match (assurance c, Mfa.requirement Mfa.Single_factor, Mfa.requirement Mfa.Multi_factor) with
      | Some current, Ok single, Ok multi ->
        current.level = Mfa.Single_factor
        && Result.is_ok (Mfa.require single current)
        &&
        let blocked = require_assurance multi () c in
        (match Conn.resp blocked with Some r -> r.H.status = 403 | None -> false)
      | _ -> false)

let%test "role and permission guards deny by default and allow declared grants" =
  let admin_access = Roles.Permission.v_exn "admin.access" in
  (* the policy is declared as CODE and handed to make ONCE — guards read it, no per-call threading *)
  let policy = Roles.policy [ Roles.role Roles.Role.admin [ admin_access ] ] in
  let a = make ~secret:"accounts-test-secret" ~store:(Accounts_store.memory_store ()) ~password_hasher:F.hasher ~policy () in
  match create_user a ~username:"ada" ~password:"pw" () with
  | Error _ -> false
  | Ok user -> (
    match login_with_password a (By_username "ada") ~password:"pw" with
    | Error _ -> false
    | Ok (_, token) ->
      let authenticated = Conn.make (F.get ~headers:[ ("Cookie", a.cookie ^ "=" ^ token) ] "/admin") |> paw a () in
      let denied = require_permission a admin_access () authenticated in
      let anonymous = require_role a Roles.Role.admin () (Conn.make (F.get "/admin")) in
      let allowed =
        match grant_role a user.id Roles.Role.admin with
        | Error _ -> denied
        | Ok _ ->
          Conn.make (F.get ~headers:[ ("Cookie", a.cookie ^ "=" ^ token) ] "/admin")
          |> paw a ()
          |> require_permission a admin_access ()
      in
      (match (Conn.resp denied, Conn.resp anonymous, Conn.resp allowed) with
      (* signed in without the grant: 403; anonymous: 401 (sign in first) — both status-only, brandable *)
      | Some denied, Some anonymous, None -> denied.H.status = 403 && anonymous.H.status = 401 && denied.H.body = ""
        && Paw.Headers.get denied.H.headers "content-type" = None
      | _ -> false))

let%test "password login emits success and failure audit events" =
  let store = Accounts_store.Store.minimongo () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:F.hasher () in
  match create_user a ~username:"ada" ~password:"pw" () with
  | Error _ -> false
  | Ok user ->
    let _ = login_with_password a (By_username "ada") ~password:"bad" in
    let _ = login_with_password a (By_username "ada") ~password:"pw" in
    let events = Audit.list (Accounts_store.Store.audit store) in
    List.exists
      (fun event ->
        event.Audit.kind = Audit.Login_failure && event.target_user_id = Some user.id
        && event.outcome = Audit.Failure "invalid_password")
      events
    && List.exists
         (fun event ->
           event.Audit.kind = Audit.Login && event.target_user_id = Some user.id
           && event.outcome = Audit.Success)
         events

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

let%test "complete_login_step_up keeps the challenge alive on wrong-user verification" =
  let store = Accounts_store.memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:F.hasher () in
  match (create_user a ~username:"ada" ~password:"pw" (), create_user a ~username:"grace" ~password:"pw" ()) with
  | Ok ada, Ok grace -> (
    ignore (store.mfa.Mfa.upsert (F.active_totp ada.id));
    match login_with_password_completion a (By_username "ada") ~password:"pw" with
    | Ok (Step_up_required step_up) ->
      let wrong =
        { user_id = grace.id; assurance = Mfa.assurance ~now:(fun () -> 1_000.) [ Mfa.Totp ] }
      in
      let correct = { wrong with user_id = ada.id } in
      complete_login_step_up a step_up.step_up.token wrong = Error (Login_rejected "Invalid MFA state")
      && Result.is_ok (complete_login_step_up a step_up.step_up.token correct)
    | _ -> false)
  | _ -> false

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

(* Accounts that have an authenticator, so signing in waits for a code. [account name] gives the factor, its codes (now and some steps
   later) and a way to sign in with the password; [later] lets time pass for those who count the wrong ones. *)
let%fixture with_authenticators () =
  let clock = ref 0. in
  let rate_limit = Throttle.make ~now:(fun () -> !clock) ~login:(Throttle.limit ~max_attempts:1_000 ~window:1.) () in
  let a = make ~secret:"accounts-test-secret" ~store:(Accounts_store.Store.minimongo ()) ~password_hasher:F.hasher ~rate_limit () in
  let account name =
    let u = Result.get_ok (create_user a ~username:name ~password:"pw" ()) in
    let setup = Result.get_ok (enroll_totp a u.id) in
    let at time = Mfa.totp_code ~time setup.totp in
    let factor = (Result.get_ok (confirm_totp_enrollment a setup.enrollment.id ~time:1_000. ~code:(at 1_000.))).id in
    let sign_in () =
      match login_with_password_completion a (By_username name) ~password:"pw" with
      | Ok (Step_up_required waiting) -> waiting.step_up.token
      | _ -> failwith "no second factor was asked for"
    in
    (u.id, factor, (fun ?(steps = 0) () -> at (now () +. (30. *. float_of_int steps))), sign_in)
  in
  (a, account, fun seconds -> clock := !clock +. seconds)

let%test_unit "whoever has not come past the password can neither try a code nor use up the tries of its owner" =
  let a, account, _ = with_authenticators () in
  let _, factor, code, ada = account "ada" and _, _, _, eve = account "eve" in
  let right = code () in
  let tries token code = Result.is_ok (complete_login_step_up_totp a token ~totp_id:factor ~code) in
  let made_up = Challenge.token_of_string "made.up" in
  List.iter (fun token -> ignore (tries token (F.no_code [ right ]))) (made_up :: List.init 9 (fun _ -> eve ()));
  Hunt_unit.check "not by a token that is none" (not (tries made_up right));
  Hunt_unit.check "nor by the sign-in of somebody else" (not (tries (eve ()) right));
  Hunt_unit.check "and the code is still good for its owner" (tries (ada ()) right)

let complete_login_step_up_backup t token ~code = complete_login_step_up_code t token (fun uid -> consume_backup_code t uid ~code)

let reset_password_completion t token ~password =
  Result.bind (reset_password_user t token ~password) (complete_login_unless_mfa t ~strategy:"resetPassword")

let reset_password t token ~password =
  Result.bind (reset_password_completion t token ~password) (function
    | Complete_login (user, token) -> Ok (user, token)
    | Step_up_required _ -> Error (Login_rejected "MFA step-up required"))

let%test "password policy applies to create change set and reset flows" =
  let store = Accounts_store.memory_store () in
  let a =
    make ~secret:"accounts-test-secret" ~store ~password_hasher:F.hasher
      ~password_policy:Password.strict_policy ()
  in
  let weak_create = create_user a ~username:"ada" ~email:"ada@example.com" ~password:"weak" () in
  let created = create_user a ~username:"ada" ~email:"ada@example.com" ~password:"GoodPassword1!" () in
  match created with
  | Error _ -> false
  | Ok user ->
    Result.is_error weak_create
    && Result.is_error (set_password a user.id ~password:"weak")
    && Result.is_error (change_password a user.id ~old_password:"GoodPassword1!" ~new_password:"weak")
    &&
    match issue_password_reset a "ada@example.com" with
    | Error _ | Ok None -> false
    | Ok (Some reset) -> Result.is_error (reset_password a reset.token ~password:"weak")

let%test "reset_password_completion requires step-up when active MFA exists" =
  let store = Accounts_store.memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:F.hasher () in
  match create_user a ~username:"ada" ~email:"ada@example.com" ~password:"old" () with
  | Error _ -> false
  | Ok u -> (
    ignore (store.mfa.Mfa.upsert (F.active_totp u.id));
    match issue_password_reset a "ada@example.com" with
    | Error _ | Ok None -> false
    | Ok (Some reset) -> (
      match reset_password_completion a reset.token ~password:"new" with
      | Ok (Step_up_required step_up) ->
        step_up.user.id = u.id
        && step_up.step_up.user_id = u.id
        && (match reset_password a reset.token ~password:"again" with Error (Login_rejected _) -> true | _ -> false)
        &&
        (match login_with_password_completion a (By_username "ada") ~password:"new" with
        | Ok (Step_up_required step_up) -> step_up.user.id = u.id
        | _ -> false)
      | _ -> false))

let%test_unit "a link for a new password is good for the one that was there when it was sent" =
  let a = test_accounts () in
  let u = Result.get_ok (create_user a ~username:"ada" ~email:"ada@example.com" ~password:"first" ()) in
  let link () = (Option.get (Result.get_ok (issue_password_reset a "ada@example.com"))).token in
  let sets token password = Result.is_ok (reset_password a token ~password) in
  let old = link () in
  ignore (Result.get_ok (change_password a u.id ~old_password:"first" ~new_password:"second"));
  Hunt_unit.check "not after a change" (not (sets old "stranger"));
  let one = link () and other = link () in
  ignore (Result.get_ok (login_with_password a (By_id u.id) ~password:"second"));
  Hunt_unit.check "after a sign-in" (sets one "third");
  Hunt_unit.check "not after another link" (not (sets other "stranger"));
  Hunt_unit.check "it opens" (Result.is_ok (login_with_password a (By_id u.id) ~password:"third"));
  let bob = Result.get_ok (create_user a ~username:"bob" ~email:"bob@example.com" ()) in
  let first = Option.get (Result.get_ok (issue_password_reset a "bob@example.com")) in
  Hunt_unit.check "for whoever has none yet" (sets first.token "bobs own" && Result.is_ok (login_with_password a (By_id bob.id) ~password:"bobs own"))

let enroll_account_completion t token ~password =
  Result.bind (enroll_account_user t token ~password) (complete_login_unless_mfa t ~strategy:"enrollAccount")

let%test "enroll_account_completion requires step-up when active MFA exists" =
  let store = Accounts_store.memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:F.hasher () in
  match create_user a ~username:"ada" ~email:"ada@example.com" () with
  | Error _ -> false
  | Ok u -> (
    ignore (store.mfa.Mfa.upsert (F.active_totp u.id));
    match issue_enrollment a u.id with
    | Error _ -> false
    | Ok enrollment -> (
      match enroll_account_completion a enrollment.token ~password:"pw" with
      | Ok (Step_up_required step_up) ->
        step_up.user.id = u.id
        && step_up.step_up.user_id = u.id
        &&
        (match login_with_password_completion a (By_username "ada") ~password:"pw" with
        | Ok (Step_up_required step_up) -> step_up.user.id = u.id
        | _ -> false)
      | _ -> false))

let enroll_account t token ~password =
  Result.bind (enroll_account_completion t token ~password) (function
    | Complete_login (user, token) -> Ok (user, token)
    | Step_up_required _ -> Error (Login_rejected "MFA step-up required"))

let%test_unit "a password that the rules refuse does not use up the link" =
  let ok what = function Ok x -> x | Error e -> failwith (what ^ ": " ^ string_of_error e) in
  let policy = Password.policy ~min_length:8 () in
  let a = make ~secret:"accounts-test-secret" ~store:(Accounts_store.memory_store ()) ~password_hasher:F.hasher ~password_policy:policy () in
  let try_twice what set token =
    let refused = function Error (Login_rejected why) -> Hunt_unit.contains why "8" | _ -> false in
    Hunt_unit.check (what ^ ": a short one is refused, and why") (refused (set a token ~password:"short"));
    Hunt_unit.check (what ^ ": and the next one is taken") (Result.is_ok (set a token ~password:"a longer one"));
    Hunt_unit.check (what ^ ": once") (Result.is_error (set a token ~password:"another long one"))
  in
  let ada = ok "create" (create_user a ~username:"ada" ~email:"ada@example.com" ~password:"at the start" ()) in
  try_twice "a new password" reset_password (Option.get (ok "issue" (issue_password_reset a "ada@example.com"))).token;
  ignore ada;
  let bob = ok "create" (create_user a ~username:"bob" ~email:"bob@example.com" ()) in
  try_twice "the first password" enroll_account (ok "issue" (issue_enrollment a bob.id)).token

let%test_unit "a link for a password is worth nothing in a mailbox that is not on the account any more" =
  let a = test_accounts () in
  let ada = Result.get_ok (create_user a ~username:"ada" ~email:"ada@old.example" ~password:"pw" ()) in
  let bob = Result.get_ok (create_user a ~username:"bob" ~email:"bob@old.example" ()) in
  let reset = Option.get (Result.get_ok (issue_password_reset a "ada@old.example")) in
  let enrollment = Result.get_ok (issue_enrollment a bob.id) in
  let moves (u : user) name = ignore (Result.get_ok (replace_email a u.id ~old_email:(name ^ "@old.example") ~new_email:(name ^ "@new.example"))) in
  moves ada "ada";
  moves bob "bob";
  Hunt_unit.check "the one for a new password" (Result.is_error (reset_password a reset.token ~password:"another"));
  Hunt_unit.check "the one for the first" (Result.is_error (enroll_account a enrollment.token ~password:"another"));
  Hunt_unit.check "the old password is still there" (Result.is_ok (login_with_password a (By_id ada.id) ~password:"pw"))

let verify_email_completion t token =
  Result.bind (verify_email t token) (complete_login_unless_mfa t ~strategy:"verifyEmail")

let%test "verify_email_completion requires step-up when active MFA exists" =
  let store = Accounts_store.memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:F.hasher () in
  match create_user a ~username:"ada" ~email:"ADA@example.com" ~password:"pw" () with
  | Error _ -> false
  | Ok u -> (
    ignore (store.mfa.Mfa.upsert (F.active_totp u.id));
    match issue_email_verification a u.id "ada@example.com" with
    | Error _ -> false
    | Ok issued -> (
      match verify_email_completion a issued.Email.token with
      | Ok (Step_up_required step_up) ->
        step_up.user.id = u.id
        && step_up.step_up.user_id = u.id
        &&
        (match store.users.find_user_by_id u.id with
        | Ok (Some stored) -> List.exists (fun e -> e.address = "ada@example.com" && e.verified) stored.emails
        | _ -> false)
      | _ -> false))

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

let%fixture from_ provider ?email subject =
  let key = F.identity_ok (Identity.oauth ~provider ~subject) in
  external_identity key ?email ~email_verified:(email <> None) ~service:(provider, Bson.doc [ ("id", Bson.str subject) ])

let%test_unit "an account with a second factor is not given away, whoever proves its address" =
  let a, account, _ = with_authenticators () in
  let uid, factor, code, _ = account "ada" in
  ignore (add_email a uid "ada@example.com");
  let asked = login_with_identity_completion a ~allow_signup:true ~link_verified_email:true ~strategy:"google" (from_ "google" ~email:"ada@example.com" "ada") in
  let link = Option.get (Result.get_ok (issue_password_reset a "ada@example.com")) in
  Hunt_unit.check "a link for the password leads to the second factor"
    (match reset_password_completion a link.token ~password:"new" with Ok (Step_up_required _) -> true | _ -> false);
  let kinds = List.map (fun (l : Identity.link) -> Identity.kind l.key) (Result.get_ok (linked_identities a uid)) in
  Hunt_unit.check "nothing is linked before that" (kinds = [ Identity.Password ] && has_active_mfa a (Result.get_ok (find_required_user a uid)));
  let asked = match asked with Ok (Identity_step_up_required waiting) -> waiting.step_up.token | _ -> failwith "a provider leads to the second factor" in
  let again = match login_with_password_completion a (By_username "ada") ~password:"new" with Ok (Step_up_required waiting) -> waiting.step_up.token | _ -> failwith "so does the new password" in
  Hunt_unit.check "what the first factor has opened is over with the old password" (Result.is_error (complete_login_step_up_totp a asked ~totp_id:factor ~code:(code ())));
  Hunt_unit.check "whoever has it is in" (Result.is_ok (complete_login_step_up_totp a again ~totp_id:factor ~code:(code ~steps:1 ())))

let require_complete_identity_login = function
  | Ok (Complete_identity_login login) -> Ok login
  | Ok (Identity_step_up_required _) -> Error (Login_rejected "MFA step-up required")
  | Error _ as e -> e

let login_with_identity t ?identity_store ?current_user_id ?allow_signup ?link_verified_email ?now ~strategy
    facts =
  require_complete_identity_login
    (login_with_identity_completion t ?identity_store ?current_user_id ?allow_signup ?link_verified_email ?now
       ~strategy facts)

let%fixture comes_by_ provider a address = login_with_identity a ~allow_signup:true ~link_verified_email:true ~strategy:provider (from_ provider ~email:address address)
let%fixture addresses_ (u : user) = List.map (fun e -> (e.address, e.verified)) u.emails

let%test "login_with_identity_completion branches before issuing a token when MFA is active" =
  let store = Accounts_store.memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:F.hasher () in
  let identity_store = Identity.memory_store () in
  let key = F.identity_ok (Identity.oauth ~provider:"github" ~subject:"ada") in
  match create_user a ~username:"ada" () with
  | Error _ -> false
  | Ok user ->
    ignore (store.mfa.Mfa.upsert (F.active_totp user.id));
    ignore (identity_store.attach ~created_at:1. ~user_id:user.id key);
    let facts = external_identity key in
    (match login_with_identity_completion a ~identity_store ~strategy:"github" facts with
    | Ok (Identity_step_up_required stepped) ->
      stepped.user.id = user.id
      && stepped.step_up.user_id = user.id
      && login_with_identity a ~identity_store ~strategy:"github" facts
         = Error (Login_rejected "MFA step-up required")
    | _ -> false)

let%test "login_with_identity links the current user explicitly" =
  let a = test_accounts () in
  let identity_store = Identity.memory_store () in
  let key = F.identity_ok (Identity.passkey ~credential_id:"cred" ()) in
  match create_user a ~username:"ada" () with
  | Error _ -> false
  | Ok user ->
    let facts = external_identity key in
    (match login_with_identity a ~identity_store ~current_user_id:user.id ~strategy:"passkey" facts with
    | Ok r ->
      (not r.created)
      && r.linked <> None
      && r.user.id = user.id
      && (match identity_store.find key with Some link -> link.Identity.user_id = user.id | None -> false)
    | Error _ -> false)

let%test "login_with_identity can auto-link a verified email when enabled" =
  let a = test_accounts () in
  let identity_store = Identity.memory_store () in
  let key = F.identity_ok (Identity.oidc ~issuer:"https://idp.example" ~connection:"main" ~subject:"sub") in
  match create_user a ~email:"ada@example.com" () with
  | Error _ -> false
  | Ok user ->
    let facts = external_identity key ~email:"ADA@example.com" ~email_verified:true in
    (match login_with_identity a ~identity_store ~link_verified_email:true ~strategy:"oidc" facts with
    | Ok r -> (not r.created) && r.linked <> None && r.user.id = user.id
    | Error _ -> false)

let%test "login_with_identity does not auto-link unverified email" =
  let a = test_accounts () in
  let identity_store = Identity.memory_store () in
  let key = F.identity_ok (Identity.oidc ~issuer:"https://idp.example" ~connection:"main" ~subject:"sub") in
  match create_user a ~email:"ada@example.com" () with
  | Error _ -> false
  | Ok _ ->
    let facts = external_identity key ~email:"ada@example.com" in
    login_with_identity a ~identity_store ~link_verified_email:true ~strategy:"oidc" facts = Error User_not_found

let%test_unit "an address that was only typed in opens nothing, and goes to whoever has it" =
  let a = test_accounts () in
  let ada = Result.get_ok (create_user a ~username:"ada" ~email:"ada@example.com" ~password:"pw" ()) in
  ignore (add_email a ~verified:true ada.id "ada@example.com");
  let slip = "ad@example.com" in
  ignore (add_email a ada.id slip);
  let adas () = addresses_ (fst (Result.get_ok (login_with_password a (By_username "ada") ~password:"pw"))) in
  Hunt_unit.check "no link for the password goes there" (issue_password_reset a slip = Ok None);
  let comes ?username ~allow_signup () =
    login_with_identity a ~allow_signup ~link_verified_email:true ~strategy:"google" { (from_ "google" ~email:slip "ad") with username }
  in
  Hunt_unit.check "where nobody signs up like this, nobody gets in" (comes ~allow_signup:false () = Error User_not_found);
  Hunt_unit.check "nor with a name that is taken" (Result.is_error (comes ~username:"ada" ~allow_signup:true ()));
  Hunt_unit.check "and Ada still has it" (adas () = [ ("ada@example.com", true); (slip, false) ]);
  let other = Result.get_ok (comes ~allow_signup:true ()) in
  Hunt_unit.check "its owner has an account of their own" (other.created && other.user.id <> ada.id && addresses_ other.user = [ (slip, true) ]);
  Hunt_unit.check "and Ada has hers" (adas () = [ ("ada@example.com", true) ])

let%test_unit "a provider that has checked an address proves it, so the next one takes nothing away" =
  let a = test_accounts () in
  let first = Result.get_ok (comes_by_ "google" a "ada@example.com") in
  Hunt_unit.check "when somebody signs up" (addresses_ first.user = [ ("ada@example.com", true) ]);
  let before_this_was_so (u : user) = Ok { u with emails = List.map (fun e -> { e with verified = false }) u.emails } in
  ignore (a.store.users.update_user first.user.id before_this_was_so);
  Hunt_unit.check "when they come back" (addresses_ (Result.get_ok (comes_by_ "google" a "ada@example.com")).user = [ ("ada@example.com", true) ]);
  let second = Result.get_ok (comes_by_ "github" a "ada@example.com") in
  Hunt_unit.check "it is the same account" (second.user.id = first.user.id && not second.created);
  Hunt_unit.check "and both open it" (List.for_all (fun by -> Result.is_ok (login_with_identity a ~strategy:by (from_ by "ada@example.com"))) [ "google"; "github" ])

let%test_unit "whoever the app does not let in changes nothing" =
  let a = test_accounts () in
  ignore (Result.get_ok (create_user a ~username:"ada" ~email:"ada@example.com" ~password:"pw" ()));
  let asked = ref 0 in
  before_external_login a (fun ~strategy:_ ~identity:_ ~user:_ -> incr asked; false);
  Hunt_unit.check "not let in" (Result.is_error (comes_by_ "google" a "ada@example.com") && !asked = 1);
  Hunt_unit.check "the password is still good" (Result.is_ok (login_with_password a (By_username "ada") ~password:"pw"))

let%test "before_external_login vetoes an external login before a session is minted" =
  let a = make ~secret:"accounts-test-secret" ~store:(Accounts_store.Store.minimongo ()) ~password_hasher:F.hasher () in
  before_external_login a (fun ~strategy:_ ~identity ~user:_ -> identity.email <> Some "blocked@x.test");
  let login email =
    let key = F.identity_ok (Identity.oauth ~provider:"github" ~subject:email) in
    login_with_identity a ~allow_signup:true ~strategy:"github" (external_identity key ~email ~email_verified:true)
  in
  (match login "blocked@x.test" with Error (Login_rejected _) -> true | _ -> false)
  && (match login "ok@x.test" with Ok _ -> true | _ -> false)

let%test "Store.minimongo persists identity links for external login" =
  let store = Accounts_store.Store.minimongo () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:F.hasher () in
  let key = F.identity_ok (Identity.oauth ~provider:"github" ~subject:"ada") in
  let facts = external_identity key ~email:"ada@example.com" ~email_verified:true in
  match login_with_identity a ~allow_signup:true ~strategy:"github" facts with
  | Error _ -> false
  | Ok first -> (
    match login_with_identity a ~strategy:"github" facts with
    | Ok second -> first.user.id = second.user.id && (Accounts_store.Store.identities store).find key <> None
    | Error _ -> false)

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

let%test "oauth credential handshake: issue then consume binds the user, single-use, secret-checked" =
  let a = test_accounts () in
  match create_user a ~username:"ada" ~password:"pw" () with
  | Error _ -> false
  | Ok u -> (
    match issue_oauth_credential a ~user_id:u.id ~provider:"github" () with
    | Error _ -> false
    | Ok (ct, cs) ->
      let first = consume_oauth_credential a ~credential_token:ct ~credential_secret:cs in
      let replay = consume_oauth_credential a ~credential_token:ct ~credential_secret:cs in
      let wrong_secret =
        match issue_oauth_credential a ~user_id:u.id () with
        | Ok (ct2, _) -> consume_oauth_credential a ~credential_token:ct2 ~credential_secret:"not-the-secret"
        | Error _ -> Ok ("unexpected", None)
      in
      (* the consumed token returns the bound user + provider; a replay and a wrong secret both fail *)
      first = Ok (u.id, Some "github") && Result.is_error replay && Result.is_error wrong_secret)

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

let%test "register_passkey_credential persists and links the credential" =
  let store = Accounts_store.Store.minimongo () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:F.hasher () in
  match create_user a ~username:"ada" () with
  | Error _ -> false
  | Ok user ->
    let credential = F.passkey_credential user.id in
    (match register_passkey_credential a credential with
    | Error _ -> false
    | Ok link ->
      link.user_id = user.id
      && Option.fold ~none:false
           ~some:(fun stored -> F.same_passkey stored credential)
           ((Accounts_store.Store.passkeys store).find credential.id)
      &&
      match Passkey.identity credential with
      | Ok key -> (Accounts_store.Store.identities store).find key <> None
      | Error _ -> false)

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
    | Ok (live, Some u) when not (is_of_today s live u) -> Error Invalid_token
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

let%test "paw assigns user_id from signed login cookie" =
  let a = test_accounts () in
  match create_user a ~username:"ada" ~password:"pw" () with
  | Error _ -> false
  | Ok u -> (
    match login_with_password a (By_username "ada") ~password:"pw" with
    | Error _ -> false
    | Ok (_, token) ->
      let c0 = Conn.make (F.get "/") in
      let c1 = Conn.text (set_login_cookie a c0 token) "ok" in
      let set_cookie = match Paw.Headers.get_all (F.finalized c1).H.headers "set-cookie" with s :: _ -> s | [] -> "" in
      let c2 = paw a () (Conn.make (F.get ~headers:[ ("Cookie", F.cookie_of set_cookie) ] "/")) in
      user_id c2 = Some u.id)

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

let%test "logout clears same-request user_id" =
  let a = test_accounts () in
  match create_user a ~username:"ada" ~password:"pw" () with
  | Error _ -> false
  | Ok _ -> (
    match login_with_password a (By_username "ada") ~password:"pw" with
    | Error _ -> false
    | Ok (_, token) ->
      let c = paw a () (Conn.make (F.get ~headers:[ ("Cookie", a.cookie ^ "=" ^ token) ] "/")) in
      let c = logout a c in
      user_id c = None && auth_context c = None)

(* All sessions but this one, if it is one of theirs. *)
let logout_other_clients t ?current_sid uid =
  Result.bind (t.store.users.bump_auth_epoch uid) (fun epoch ->
      end_other_sessions t uid ~epoch current_sid)

let%test "link_current_identity uses the authenticated request user, as long as the session lives" =
  let store = Accounts_store.Store.minimongo () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:F.hasher () in
  let key = F.identity_ok (Identity.oauth ~provider:"github" ~subject:"ada") in
  match create_user a ~username:"ada" ~password:"pw" () with
  | Error _ -> false
  | Ok user -> (
    match login_with_password a (By_username "ada") ~password:"pw" with
    | Error _ -> false
    | Ok (_, token) ->
      let c =
        paw a ()
          (Conn.make
             (H.make_request ~meth:H.GET ~path:"/settings" ~headers:[ ("Cookie", a.cookie ^ "=" ^ token) ] ()))
      in
      link_current_identity a c (external_identity key) <> Error User_not_found
      && Option.fold ~none:false ~some:(fun link -> link.Identity.user_id = user.id)
           ((Accounts_store.Store.identities store).find key)
      && link_current_identity a
           (Conn.make (H.make_request ~meth:H.GET ~path:"/settings" ()))
           (external_identity key)
         = Error User_not_found
      &&
      let another = F.identity_ok (Identity.oauth ~provider:"github" ~subject:"eve") in
      Result.is_ok (logout_other_clients a user.id)
      && link_current_identity a c (external_identity another) = Error User_not_found)

let verify_token t token =
  (* a token that is presented (a live connection that resumes, an API) is looked up each time *)
  Result.map
    (fun (s : session) ->
      ignore (t.store.tokens.touch ~hashed:(sha256_hex token) ~now:(now ()));
      s.uid)
    (Result.bind (verify_session t token) (fun s -> checked_session t s token))

(* A password write is a security action: it must TERMINATE every pre-existing session, not merely bump
   the epoch. The epoch is invisible to the ROW-checking surfaces that are zero-EPOCH by design — the
   bearer/DDP-resume path ([verify_token]) and [list_sessions]/[login_with_token] — when
   [validate_every_request=false]: a live token row keeps authenticating there past a reset (proven by
   the [:584] guard above). Pruning the token rows closes that. These guards run on a
   [validate_every_request=false] instance — exactly where the OLD behaviour leaked — and assert the
   pre-existing token is now dead on [verify_token] and that [list_sessions] is empty (the ROW is gone).
   They FAIL on the pre-fix engine (the row stays live ⇒ [verify_token] = [Ok], list non-empty).

   The cookie [paw] path is separately asserted on a [validate_every_request=true] instance (the only
   mode in which that path consults the store at all): the full stack rejects a reset session there. *)
let%fixture cookie_user_id_ a token =
  let c = paw a () (Conn.make (F.get ~headers:[ ("Cookie", a.cookie ^ "=" ^ token) ] "/")) in
  user_id c

let%test "Store.minimongo supports password login and epoch revocation" =
  let store = Accounts_store.Store.minimongo () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:F.hasher ~validate_every_request:true () in
  match create_user a ~username:"Ada" ~email:"ADA@example.com" ~password:"pw" () with
  | Error _ -> false
  | Ok user -> (
    match login_with_password a (By_email "ada@example.com") ~password:"pw" with
    | Error _ -> false
    | Ok (_, token) ->
      Accounts_store.Store.ensure_indexes store;
      logout_other_clients a user.id = Ok ()
      && verify_token a token = Error Invalid_token
      && Result.is_ok (login_with_password a (By_username "ada") ~password:"pw"))

let%test "login_with_password issues a verifiable token" =
  let a = test_accounts () in
  match create_user a ~username:"ada" ~password:"pw" () with
  | Error _ -> false
  | Ok u -> (
    match login_with_password a (By_username "ada") ~password:"pw" with
    | Ok (_, token) -> verify_token a token = Ok u.id
    | Error _ -> false)

let%test "complete_login_step_up issues an MFA-bearing session" =
  let store = Accounts_store.memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:F.hasher () in
  match create_user a ~username:"ada" ~password:"pw" () with
  | Error _ -> false
  | Ok u -> (
    ignore (store.mfa.Mfa.upsert (F.active_totp u.id));
    match login_with_password_completion a (By_username "ada") ~password:"pw" with
    | Ok (Step_up_required step_up) -> (
      let verified = { user_id = u.id; assurance = Mfa.assurance ~now:(fun () -> 1_000.) [ Mfa.Totp ] } in
      match complete_login_step_up a step_up.step_up.token verified with
      | Error _ -> false
      | Ok (user, token) -> (
        let req = H.make_request ~meth:H.GET ~path:"/" ~headers:[ ("Cookie", a.cookie ^ "=" ^ token) ] () in
        let c = paw a () (Conn.make req) in
        match (auth_context c, assurance c, Mfa.requirement Mfa.Multi_factor) with
        | Some ctx, Some session_assurance, Ok requirement ->
          user.id = u.id
          && verify_token a token = Ok u.id
          && ctx.strategy = "password"
          && List.exists (same_mfa_factor Mfa.Totp) ctx.factors
          && Mfa.require requirement session_assurance = Ok ()
          && complete_login_step_up a step_up.step_up.token verified
             = Error (Login_rejected (Mfa.string_of_error (Mfa.Challenge_error Challenge.Already_consumed)))
        | _ -> false))
	    | _ -> false)

let%test "set_password changes the login secret and bumps the auth epoch" =
  let store = Accounts_store.memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:F.hasher ~validate_every_request:true () in
  match create_user a ~username:"ada" ~password:"old" () with
  | Error _ -> false
  | Ok u -> (
    match login_with_password a (By_username "ada") ~password:"old" with
    | Error _ -> false
    | Ok (_, old_token) ->
      set_password a u.id ~password:"new" = Ok ()
      && verify_token a old_token = Error Invalid_token
      && login_with_password a (By_username "ada") ~password:"old" = Error Invalid_password
      && Result.is_ok (login_with_password a (By_username "ada") ~password:"new"))

let%test "change_password requires the old password and bumps the auth epoch" =
  let store = Accounts_store.memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:F.hasher ~validate_every_request:true () in
  match create_user a ~username:"ada" ~password:"old" () with
  | Error _ -> false
  | Ok u -> (
    match login_with_password a (By_username "ada") ~password:"old" with
    | Error _ -> false
    | Ok (_, old_token) ->
      change_password a u.id ~old_password:"bad" ~new_password:"new" = Error Invalid_password
      && change_password a u.id ~old_password:"old" ~new_password:"new" = Ok ()
      && verify_token a old_token = Error Invalid_token
      && login_with_password a (By_username "ada") ~password:"old" = Error Invalid_password
      && Result.is_ok (login_with_password a (By_username "ada") ~password:"new"))

let%test "reset_password consumes a single-use token and returns a fresh session" =
  let store = Accounts_store.memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:F.hasher ~validate_every_request:true () in
  match create_user a ~username:"ada" ~email:"ADA@example.com" ~password:"old" () with
  | Error _ -> false
  | Ok u -> (
    match login_with_password a (By_username "ada") ~password:"old" with
    | Error _ -> false
    | Ok (_, old_token) -> (
      match issue_password_reset a "ada@example.com" with
      | Error _ | Ok None -> false
      | Ok (Some reset) -> (
        match reset_password a reset.token ~password:"new" with
        | Error _ -> false
        | Ok (updated, fresh_token) ->
          updated.id = u.id
          && verify_token a old_token = Error Invalid_token
          && verify_token a fresh_token = Ok u.id
          && (match reset_password a reset.token ~password:"again" with Error (Login_rejected _) -> true | _ -> false)
          && login_with_password a (By_username "ada") ~password:"old" = Error Invalid_password
          && Result.is_ok (login_with_password a (By_username "ada") ~password:"new"))))

let%test "initial enrollment sets the first password and signs in" =
  let a = test_accounts () in
  match create_user a ~username:"ada" ~email:"ada@example.com" () with
  | Error _ -> false
  | Ok u -> (
    match issue_enrollment a u.id with
    | Error _ -> false
    | Ok enrollment -> (
      match enroll_account a enrollment.token ~password:"pw" with
      | Error _ -> false
      | Ok (user, token) ->
        user.id = u.id
        && verify_token a token = Ok u.id
        && issue_enrollment a u.id = Error (Login_rejected "User already has a password")
        && Result.is_ok (login_with_password a (By_username "ada") ~password:"pw")))

let%test "unlink_identity allows removing one of several usable credentials and bumps epoch" =
  let store = Accounts_store.memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:F.hasher ~validate_every_request:true () in
  match create_user a ~username:"ada" ~email:"ada@example.com" ~password:"pw" () with
  | Error _ -> false
  | Ok u -> (
    match login_with_password a (By_username "ada") ~password:"pw" with
    | Error _ -> false
    | Ok (_, old_token) -> (
      match issue_email_verification a u.id "ada@example.com" with
      | Error _ -> false
      | Ok issued -> (
        match verify_email a issued.token with
        | Error _ -> false
        | Ok _ ->
          let key = match Identity.email ~verified:true "ada@example.com" with Ok key -> key | Error _ -> assert false in
          let removed = Result.is_ok (unlink_identity a u.id key) in
          let unlinked =
            match linked_identities a u.id with
            | Error _ -> false
            | Ok links -> not (List.exists (fun (link : Identity.link) -> Identity.equal link.key key) links)
          in
          removed && verify_token a old_token = Error Invalid_token && unlinked)))

let%test "merge_identities moves source links and revokes both users" =
  let store = Accounts_store.memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:F.hasher ~validate_every_request:true () in
  match
    ( create_user a ~username:"old" ~password:"oldpw" (),
      create_user a ~username:"new" ~password:"newpw" () )
  with
  | Ok old_user, Ok new_user -> (
    let key = match Identity.oauth ~provider:"github" ~subject:"ada" with Ok key -> key | Error _ -> assert false in
    let facts = external_identity key in
    match login_with_identity a ~current_user_id:old_user.id ~strategy:"github" facts with
    | Error _ -> false
    | Ok _ -> (
      match
        ( login_with_password a (By_username "old") ~password:"oldpw",
          login_with_password a (By_username "new") ~password:"newpw" )
      with
      | Ok (_, old_token), Ok (_, new_token) -> (
        match merge_identities a ~from_user_id:old_user.id ~into_user_id:new_user.id with
        | Error _ -> false
        | Ok plan ->
          List.exists (fun (link : Identity.link) -> Identity.equal link.key key && link.user_id = new_user.id) plan.Identity.move
          && verify_token a old_token = Error Invalid_token
          && verify_token a new_token = Error Invalid_token
          &&
          match linked_identities a new_user.id with
          | Error _ -> false
          | Ok links -> List.exists (fun (link : Identity.link) -> Identity.equal link.key key) links)
      | _ -> false))
  | _ -> false

let%test "login_with_token refreshes a valid token" =
  let a = test_accounts () in
  match create_user a ~username:"ada" ~password:"pw" () with
  | Error _ -> false
  | Ok u -> (
    match login_with_password a (By_username "ada") ~password:"pw" with
    | Error _ -> false
    | Ok (_, token) -> (
      match login_with_token a token with
      | Ok (u', fresh) -> u'.id = u.id && Result.is_ok (verify_token a fresh)
      | Error _ -> false))

(* the multi-tab case: tabs share ONE stored token and resume concurrently. The first resume rotates it;
   a sibling's resume with the same (now rotated-away) token must still succeed inside the grace window
   — an instant revoke logged every other tab out. The old row's deadline shrinks to the window and a
   second resume never extends it. *)
let%test "resume rotation keeps the presented token alive for the grace window (multi-tab)" =
  let a = test_accounts () in
  match create_user a ~username:"ada" ~password:"pw" () with
  | Error _ -> false
  | Ok u -> (
    match login_with_password a (By_username "ada") ~password:"pw" with
    | Error _ -> false
    | Ok (_, shared) -> (
      let old_deadline () =
        match a.store.tokens.list_for_user u.id ~now:0. with
        | Ok rows -> List.fold_left (fun m (r : session_info) -> Float.min m r.expires_at) infinity rows
        | Error _ -> nan
      in
      match (login_with_token a shared, login_with_token a shared) with
      | Ok (_, t1), Ok (_, t2) ->
        let horizon = Unix.gettimeofday () +. resume_grace +. 1. in
        t1 <> t2 && Result.is_ok (verify_token a t1) && Result.is_ok (verify_token a t2)
        && old_deadline () <= horizon
      | _ -> false))

let%test "login_with_token observes auth epoch revocation even on the zero-read cookie path" =
  let store = Accounts_store.memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:F.hasher ~validate_every_request:false () in
  match create_user a ~username:"ada" ~password:"pw" () with
  | Error _ -> false
  | Ok u -> (
    match login_with_password a (By_username "ada") ~password:"pw" with
    | Error _ -> false
    | Ok (_, token) ->
      (* Bump the epoch WITHOUT revoking the session row (the token-store stays live) to isolate the
         epoch axis from per-session revocation: the zero-read [verify_token] still accepts the live
         token (it is epoch-blind by design), while [login_with_token] loads the user and rejects the
         stale epoch. Going through [logout_other_clients] would now ALSO revoke the row, which is the
         separate revocation behavior covered by the token-store tests below. *)
      Result.is_ok ((Accounts_store.Store.users store).bump_auth_epoch u.id)
      && verify_token a token = Ok u.id
      && login_with_token a token = Error Invalid_token)

let%test "reset_password also kills the cookie paw path end-to-end (validate_every_request=true)" =
  (* the cookie path only consults the store when validate_every_request is on; there the pruned row +
     bumped epoch make a reset session anonymous through [paw], closing the full stack (not just the
     bearer path). *)
  let store = Accounts_store.memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:F.hasher ~validate_every_request:true () in
  match create_user a ~username:"ada" ~email:"ada@example.com" ~password:"old" () with
  | Error _ -> false
  | Ok u -> (
    match (login_with_password a (By_username "ada") ~password:"old", issue_password_reset a "ada@example.com") with
    | Ok (_, token), Ok (Some reset) ->
      cookie_user_id_ a token = Some u.id
      && Result.is_ok (reset_password_user a reset.token ~password:"new")
      && cookie_user_id_ a token = None
      && verify_token a token = Error Invalid_token
    | _ -> false)

let%test "non-active users cannot start or keep validated sessions" =
  let store = Accounts_store.memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:F.hasher ~validate_every_request:true () in
  match create_user a ~username:"ada" ~password:"pw" () with
  | Error _ -> false
  | Ok u -> (
    match login_with_password a (By_username "ada") ~password:"pw" with
    | Error _ -> false
    | Ok (_, token) -> (
      match suspend_user a u.id with
      | Error _ -> false
      | Ok suspended ->
        suspended.status = Suspended
        && login_with_password a (By_username "ada") ~password:"pw"
           = Error (Login_rejected "Account is not active")
        && verify_token a token = Error Invalid_token))

let%test "custom strategy issues a normal account token" =
  let a = test_accounts () in
  match create_user a ~username:"ada" () with
  | Error _ -> false
  | Ok u ->
    register_strategy a
      { name = "ticket"; login = (fun ~credentials -> if Bson.equal credentials (Bson.str "ok") then Ok u else Error Invalid_token) };
    (match login_with_strategy a "ticket" ~credentials:(Bson.str "ok") with
    | Ok (_, token) -> verify_token a token = Ok u.id
    | Error _ -> false)

let%test "login_with_identity creates a user when signup is allowed" =
  let a = test_accounts () in
  let identity_store = Identity.memory_store () in
  let key = F.identity_ok (Identity.oauth ~provider:"github" ~subject:"ada") in
  let facts =
    external_identity key ~email:"ada@example.com" ~email_verified:true ~username:"ada"
      ~service:("github", Bson.doc [ ("id", Bson.str "ada") ])
  in
  match login_with_identity a ~identity_store ~allow_signup:true ~strategy:"github" facts with
  | Error _ -> false
  | Ok r ->
    r.created
    && r.linked <> None
    && verify_token a r.token = Ok r.user.id
    && (match identity_store.find key with Some link -> link.Identity.user_id = r.user.id | None -> false)
    && List.assoc_opt "github" r.user.services <> None

let%test "login_with_identity reuses an existing identity link" =
  let a = test_accounts () in
  let identity_store = Identity.memory_store () in
  let key = F.identity_ok (Identity.oauth ~provider:"github" ~subject:"ada") in
  match create_user a ~username:"ada" () with
  | Error _ -> false
  | Ok user ->
    ignore (identity_store.attach ~created_at:1. ~user_id:user.id key);
    let facts = external_identity key in
    (match login_with_identity a ~identity_store ~strategy:"github" facts with
    | Ok r -> (not r.created) && r.linked = None && r.user.id = user.id && verify_token a r.token = Ok user.id
    | Error _ -> false)

let%test "login_with_passkey_assertion persists counter update and issues a token" =
  let store = Accounts_store.Store.minimongo () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:F.hasher () in
  match create_user a ~username:"ada" () with
  | Error _ -> false
  | Ok user ->
    let credential = F.passkey_credential user.id in
    (match register_passkey_credential a credential with
    | Error _ -> false
    | Ok _ ->
      let updated = { credential with sign_count = 2l; last_used_at = Some 2_000. } in
      let assertion =
        {
          Passkey.credential = updated;
          user_present = true;
          user_verified = false;
          backup_eligible = false;
          backed_up = false;
        }
      in
      match login_with_passkey_assertion a assertion with
      | Error _ -> false
      | Ok login ->
        login.user.id = user.id
        && Result.is_ok (verify_token a login.token)
        && Option.fold ~none:false
             ~some:(fun stored -> F.same_passkey stored updated)
             ((Accounts_store.Store.passkeys store).find credential.id))

let%test "login_with_email_link consumes challenge and signs up" =
  let a = test_accounts () in
  let identity_store = Identity.memory_store () in
  let email = F.email_helper () in
  let address =
    match Email.normalize "ADA@example.com" with Ok a -> a | Error e -> failwith (Email.string_of_error e)
  in
  match Email.issue_login_link email (Email.binding address) with
  | Error _ -> false
  | Ok issued -> (
    match login_with_email_link a ~identity_store email ~allow_signup:true issued.token with
    | Error _ -> false
    | Ok r ->
      r.created
      && verify_token a r.token = Ok r.user.id
      && List.exists (fun e -> e.address = "ada@example.com") r.user.emails)

let%test "login_with_oidc delegates to identity resolver" =
  let a = test_accounts () in
  let identity_store = Identity.memory_store () in
  let key = F.identity_ok (Identity.oidc ~issuer:"https://idp.example" ~connection:"main" ~subject:"sub") in
  let email_key = F.identity_ok (Identity.email ~verified:true "ada@example.com") in
  let claims : Oidc.claims =
    {
      issuer = "https://idp.example";
      subject = "sub";
      audience = [ "client" ];
      authorized_party = None;
      expires_at = 2_000.;
      not_before = None;
      issued_at = None;
      nonce = Some "nonce";
      email = Some "ada@example.com";
      email_verified = Some true;
      hosted_domain = None;
      tenant = None;
      groups = [];
    }
  in
  let principal : Oidc.principal =
    {
      identity = key;
      email_identity = Some email_key;
      email = Some "ada@example.com";
      email_verified = true;
      org_id = None;
      groups = [];
      claims;
    }
  in
  match login_with_oidc a ~identity_store ~allow_signup:true principal with
  | Ok r -> r.created && verify_token a r.token = Ok r.user.id
  | Error _ -> false

let%test "login_with_saml defaults signup to principal allow_jit" =
  let a = test_accounts () in
  let identity_store = Identity.memory_store () in
  let key = F.identity_ok (Identity.saml ~connection:"corp" ~name_id:"ada@example.com" ()) in
  let email_key = F.identity_ok (Identity.email ~verified:true "ada@example.com") in
  let assertion : Saml.assertion =
    {
      issuer = "https://idp.example";
      audience = "sp";
      recipient = "https://app.test/saml/acs";
      destination = None;
      in_response_to = Some "req";
      not_before = None;
      not_on_or_after = None;
      name_id = "ada@example.com";
      name_id_format = None;
      external_id = None;
      email = Some "ada@example.com";
      attributes = [];
      session_index = None;
    }
  in
  let principal : Saml.principal =
    {
      identity = key;
      email_identity = Some email_key;
      email = Some "ada@example.com";
      allow_jit = true;
      org_id = None;
      session_index = None;
      signature_key_fingerprint = None;
      attributes = [];
      assertion;
    }
  in
  match login_with_saml a ~identity_store principal with
  | Ok r -> r.created && verify_token a r.token = Ok r.user.id
  | Error _ -> false

let%test "epoch validation rejects old tokens when enabled" =
  let store = Accounts_store.memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:F.hasher ~validate_every_request:true () in
  match create_user a ~username:"ada" ~password:"pw" () with
  | Error _ -> false
  | Ok u -> (
    match login_with_password a (By_username "ada") ~password:"pw" with
    | Error _ -> false
    | Ok (_, token) ->
      let _ = logout_other_clients a u.id in
      verify_token a token = Error Invalid_token)

(* the session for an account the app just created — the password was hashed once, on create; hashing it
   again to "log in" would double the signup's cost for nothing *)
let login_new_user t (u : user) = finish_login t ~strategy:"password" u

let%test "signing up then in hashes the password once, and the session is the new user's" =
  let hashes = ref 0 in
  let hasher = { F.hasher with hash = (fun ~password -> incr hashes; F.hasher.hash ~password) } in
  let a = make ~secret:"accounts-test-secret" ~store:(Accounts_store.memory_store ()) ~password_hasher:hasher () in
  match create_user a ~email:"new@example.com" ~password:"correct horse battery" () with
  | Error _ -> false
  | Ok u -> (
    match login_new_user a u with
    | Ok (_, token) -> !hashes = 1 && verify_token a token = Ok u.id
    | Error _ -> false)

let login_with_email_otp t ?identity_store email ?current_user_id ?allow_signup ?(link_verified_email = true)
    ?now ~token ~code () =
  match Email.consume_otp email ~token ~code with
  | Error e -> Error (email_error e)
  | Ok record ->
    login_with_email_record t ?identity_store ?current_user_id ?allow_signup ~link_verified_email ?now
      ~strategy:"email_otp" record

let%test_unit "whoever waits in an account that has the address of somebody else has nothing of it when they come [budget 250ms: eight accounts, each with a passkey]" =
  let ok = function Ok x -> x | Error e -> failwith (string_of_error e) in
  let ada = "ada@example.com" in
  let by_a_provider a = (ok (comes_by_ "google" a ada)).user in
  let by_a_mailed_code a =
    let email = email_service a () in
    let sent = Result.get_ok (Email.issue_otp email (Email.binding (Result.get_ok (Email.normalize ada)))) in
    (ok (login_with_email_otp a email ~token:sent.token ~code:sent.code ())).user
  in
  let by_a_link_for_the_password a = fst (ok (reset_password a (Option.get (ok (issue_password_reset a ada))).token ~password:"adas")) in
  let by_a_link_for_the_first_password a =
    (* the account has none, for its owner was never there; somebody else was *)
    let eve = Option.get (ok (a.store.users.find_user_by_email ada)) in
    ignore (ok (a.store.users.set_password_hash_and_bump eve.id None));
    fst (ok (enroll_account a (ok (issue_enrollment a eve.id)).token ~password:"adas"))
  in
  let waits_until (way, comes) (store_name, (store : store)) =
    let check what so = Hunt_unit.check (String.concat ", " [ store_name; way; what ]) so in
    let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:F.hasher () in
    let eve = ok (create_user a ~username:"eve" ~email:ada ~password:"eves" ()) in
    let github = from_ "github" "eve" and directory = F.identity_ok (Identity.scim ~org_id:"corp" ~external_id:"ada") in
    ignore (ok (link_identity a eve.id github));
    ignore (store.identities.Identity.attach ~created_at:1. ~user_id:eve.id directory);
    ignore (ok (register_passkey_credential a (F.passkey_credential eve.id)));
    ignore (ok (add_email a eve.id "eve@example.com"));
    ignore (ok (enroll_totp a eve.id));
    let for_the_password = (Option.get (ok (issue_password_reset a "eve@example.com"))).token in
    let for_the_address = (ok (issue_email_verification a eve.id "eve@example.com")).token in
    let _, session = ok (login_with_password a (By_username "eve") ~password:"eves") in
    let u = comes a in
    check "it is theirs" (u.id = eve.id && addresses_ u = [ (ada, true) ] && not (List.mem_assoc "github" u.services));
    let opens_nothing what attempt = check (what ^ " opens nothing") (Result.is_error attempt) in
    opens_nothing "the session" (verify_token a session);
    opens_nothing "the password" (login_with_password a (By_username "eve") ~password:"eves");
    opens_nothing "the provider" (login_with_identity a ~strategy:"github" github);
    opens_nothing "a link for the password" (reset_password a for_the_password ~password:"eves");
    opens_nothing "a link for the address" (verify_email a for_the_address);
    check "no passkey is left, nor a second factor that waits" (store.passkeys.Passkey.list ~user_id:u.id () = [] && store.mfa.Mfa.list ~user_id:u.id () = []);
    check "what the directory has linked stays" (store.identities.Identity.find directory <> None);
    ignore (ok (set_password a u.id ~password:"hers"));
    ignore (ok (comes_by_ "google" a ada));
    check "and what the owner sets up stays, too" (Result.is_ok (login_with_password a (By_email ada) ~password:"hers"))
  in
  List.iter
    (fun way -> List.iter (waits_until way) [ ("in memory", Accounts_store.memory_store ()); ("in a database", Accounts_store.Store.minimongo ()) ])
    [ ("by a provider", by_a_provider); ("by a mailed code", by_a_mailed_code); ("by a link for the password", by_a_link_for_the_password);
      ("by a link for the first password", by_a_link_for_the_first_password) ]

(* Who has only a live connection gets a token of the same session, and the cookie of the page is good as before. Without a session there
   is a new one. *)
let logout_other_clients_and_refresh t ?current_sid uid =
  let ( let* ) = Result.bind in
  let* sessions = t.store.tokens.list_for_user uid ~now:(now ()) in
  let renews = List.find_opt (fun (i : session_info) -> Some i.session_id = current_sid) sessions in
  let* () = logout_other_clients t ?current_sid uid in
  let* user = find_required_user t uid in
  finish_login t ?renews ~strategy:"resume" user

let%test "logout_other_clients_and_refresh invalidates old tokens and returns a usable replacement" =
  let store = Accounts_store.memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:F.hasher ~validate_every_request:true () in
  match create_user a ~username:"ada" ~password:"pw" () with
  | Error _ -> false
  | Ok u -> (
    match login_with_password a (By_username "ada") ~password:"pw" with
    | Error _ -> false
    | Ok (_, old_token) -> (
      match logout_other_clients_and_refresh a u.id with
      | Error _ -> false
      | Ok (user, fresh_token) ->
        user.id = u.id && verify_token a old_token = Error Invalid_token
        && verify_token a fresh_token = Ok u.id))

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

let%test "reset_password prunes the session rows: verify_token + list_sessions die (zero-read leak closed)" =
  let store = Accounts_store.memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:F.hasher ~validate_every_request:false () in
  match create_user a ~username:"ada" ~email:"ada@example.com" ~password:"old" () with
  | Error _ -> false
  | Ok u -> (
    match (login_with_password a (By_username "ada") ~password:"old", issue_password_reset a "ada@example.com") with
    | Ok (_, token), Ok (Some reset) ->
      (* before the reset the live token authenticates on the zero-read bearer path *)
      verify_token a token = Ok u.id
      && Result.is_ok (reset_password_user a reset.token ~password:"new")
      (* after the reset the pre-existing session is gone — not just on [login_with_token] *)
      && verify_token a token = Error Invalid_token
      && login_with_token a token = Error Invalid_token
      && (match list_sessions a u.id with Ok [] -> true | _ -> false)
    | _ -> false)

let%test "set_password prunes the session rows: verify_token + list_sessions die (zero-read leak closed)" =
  let store = Accounts_store.memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:F.hasher ~validate_every_request:false () in
  match create_user a ~username:"ada" ~password:"old" () with
  | Error _ -> false
  | Ok u -> (
    match login_with_password a (By_username "ada") ~password:"old" with
    | Error _ -> false
    | Ok (_, token) ->
      verify_token a token = Ok u.id
      && set_password a u.id ~password:"new" = Ok ()
      && verify_token a token = Error Invalid_token
      && (match list_sessions a u.id with Ok [] -> true | _ -> false))

let%test "enroll_account prunes the session rows: verify_token + list_sessions die (zero-read leak closed)" =
  let store = Accounts_store.memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:F.hasher ~validate_every_request:false () in
  (* enrollment is for a password-LESS user (issue_enrollment refuses if a password exists). Such a
     user can still hold a live session (e.g. a prior passwordless / external login). Mint one directly
     via [finish_login], then enroll: the enrollment sets the first password and must revoke the row. *)
  match create_user a ~username:"ada" ~email:"ada@example.com" () with
  | Error _ -> false
  | Ok u -> (
    match (finish_login a ~strategy:"test" u, issue_enrollment a u.id) with
    | Ok (_, token), Ok en ->
      verify_token a token = Ok u.id
      && Result.is_ok (enroll_account_user a en.token ~password:"fresh")
      && verify_token a token = Error Invalid_token
      && (match list_sessions a u.id with Ok [] -> true | _ -> false)
    | _ -> false)

let%test "change_password revokes OTHER sessions but keeps the calling session (sid in scope)" =
  let store = Accounts_store.memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:F.hasher ~validate_every_request:false () in
  match create_user a ~username:"ada" ~password:"old" () with
  | Error _ -> false
  | Ok u -> (
    (* two devices: [other] is a stale session that must die; [current] is the device performing the
       change and must survive (Meteor's changePassword keeps the caller logged in). *)
    match
      (login_with_password a (By_username "ada") ~password:"old", login_with_password a (By_username "ada") ~password:"old")
    with
    | Ok (_, other_token), Ok (_, current_token) -> (
      (* the change runs in the context of [current_token]'s session — resolve its sid and pass it *)
      match verify_session a current_token with
      | Error _ -> false
      | Ok current ->
        verify_token a other_token = Ok u.id
        && change_password a ~current_sid:current.sid u.id ~old_password:"old" ~new_password:"new" = Ok ()
        (* the OTHER session is terminated on the bearer path *)
        && verify_token a other_token = Error Invalid_token
        (* the calling session is preserved: its row survives, so it still authenticates *)
        && verify_token a current_token = Ok u.id
        && (match list_sessions a u.id with Ok [ s ] -> s.session_id = current.sid | _ -> false))
    | _ -> false)

let%test "change_password with no current_sid revokes ALL sessions (security-first default)" =
  let store = Accounts_store.memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:F.hasher ~validate_every_request:false () in
  match create_user a ~username:"ada" ~password:"old" () with
  | Error _ -> false
  | Ok u -> (
    match login_with_password a (By_username "ada") ~password:"old" with
    | Error _ -> false
    | Ok (_, token) ->
      verify_token a token = Ok u.id
      (* default arg (no sid in scope, e.g. the DDP path) ⇒ every session dies *)
      && change_password a u.id ~old_password:"old" ~new_password:"new" = Ok ()
      && verify_token a token = Error Invalid_token
      && (match list_sessions a u.id with Ok [] -> true | _ -> false))

let%test "list_sessions returns one entry per live session with configurable-expiry metadata" =
  let store = Accounts_store.memory_store () in
  let lifetime = 3600. in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:F.hasher ~lifetime () in
  match create_user a ~username:"ada" ~password:"pw" () with
  | Error _ -> false
  | Ok u -> (
    match
      (login_with_password a (By_username "ada") ~password:"pw", login_with_password a (By_username "ada") ~password:"pw")
    with
    | Ok _, Ok _ -> (
      match list_sessions a u.id with
      | Ok sessions ->
        List.length sessions = 2
        && List.for_all (fun (s : session_info) -> s.user_id = u.id && s.strategy = "password") sessions
        (* [expires_at] tracks the configurable [lifetime] (loginExpirationInDays equivalent). *)
        && List.for_all (fun (s : session_info) -> Float.abs (s.expires_at -. s.created_at -. lifetime) < 1.) sessions
      | Error _ -> false)
    | _ -> false)

let%test "logout_other_clients revokes token rows so verify_token fails even on the zero-read path" =
  let store = Accounts_store.memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:F.hasher ~validate_every_request:false () in
  match create_user a ~username:"ada" ~password:"pw" () with
  | Error _ -> false
  | Ok u -> (
    match login_with_password a (By_username "ada") ~password:"pw" with
    | Ok (_, token) ->
      verify_token a token = Ok u.id
      && logout_other_clients a u.id = Ok ()
      && verify_token a token = Error Invalid_token
      && (match list_sessions a u.id with Ok [] -> true | _ -> false)
    | Error _ -> false)

let%test "token store reads rows past expiry as absent and gc_expired prunes them" =
  let store = Accounts_store.memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:F.hasher ~lifetime:3600. () in
  match create_user a ~username:"ada" ~password:"pw" () with
  | Error _ -> false
  | Ok u -> (
    match login_with_password a (By_username "ada") ~password:"pw" with
    | Ok _ -> (
      let tokens = Accounts_store.Store.tokens store in
      let future = now () +. 7200. (* past the 3600s lifetime *) in
      match (list_sessions a u.id, tokens.list_for_user u.id ~now:future) with
      | Ok [ _ ], Ok [] -> (
        (* a future-dated gc prunes the one expired row; a second pass finds nothing *)
        match tokens.gc_expired ~now:future with
        | Ok 1 -> ( match tokens.gc_expired ~now:future with Ok 0 -> true | _ -> false)
        | _ -> false)
      | _ -> false)
    | Error _ -> false)

let%test_unit "what ends the sessions of an account also ends one that is just coming to be [budget 250ms: forty accounts]" =
  let ok what = function Ok x -> x | Error e -> failwith (what ^ ": " ^ string_of_error e) in
  let on (where, here, there) =
    let accounts ?(password_hasher = F.hasher) store = make ~secret:"accounts-test-secret" ~store ~password_hasher () in
    let a = accounts there in
    let check what holds = Hunt_unit.check (where ^ ": " ^ what) holds in
    let count = ref 0 in
    let account () =
      incr count;
      ok "create" (create_user a ~username:(Printf.sprintf "ada%d" !count) ~password:"old" ())
    in
    let sign_in b (u : user) = login_with_password b (By_username (Option.get u.username)) ~password:"old" in
    let is_dead = function Ok (_, token) -> Result.is_error (verify_token a token) | Error _ -> true in
    let once other = let left = ref 1 in fun () -> if !left > 0 then begin decr left; other () end in
    let ends =
      [ ("a new password", fun (u : user) -> ok "password" (set_password a u.id ~password:"new"));
        ("the end of all sessions", fun u -> ok "all" (logout_other_clients a u.id));
        ("the end of the account", fun u -> ignore (ok "disable" (disable_user a u.id))) ]
    in
    let each (what, it) =
      let u = account () in
      let other = once (fun () -> it u) in
      let verify ~password ~hash = let right = F.hasher.verify ~password ~hash in other (); right in
      check ("a sign-in under way, and " ^ what) (is_dead (sign_in (accounts ~password_hasher:{ F.hasher with verify } here) u));
      let u = account () in
      let _, token = ok "sign in" (sign_in a u) in
      let other = once (fun () -> it u) in
      let find_user_by_id id = let found = here.users.find_user_by_id id in other (); found in
      let resumed = login_with_token (accounts { here with users = { here.users with find_user_by_id } }) token in
      check ("a session that is renewed, and " ^ what) (is_dead resumed && Result.is_error (verify_token a token));
      let u = account () in
      let signed_in = sign_in a u in
      it u;
      check ("a session that is there, and " ^ what) (is_dead signed_in);
      let u = account () in
      ok "second factor" (Result.map_error (fun e -> Store_error e) (here.mfa.Mfa.upsert (F.active_totp u.id)));
      match login_with_password_completion (accounts here) (By_username (Option.get u.username)) ~password:"old" with
      | Ok (Step_up_required { step_up; _ }) ->
        it u;
        let verified : mfa_verification = { user_id = u.id; assurance = Mfa.assurance [ Mfa.Totp ] } in
        check ("a sign-in that waits for the second factor, and " ^ what) (is_dead (complete_login_step_up a step_up.token verified))
      | _ -> Hunt_unit.fail "a second factor should have been asked for"
    in
    List.iter each ends;
    let u = account () in
    let _, token = ok "sign in" (sign_in a u) in
    let sid = (List.hd (ok "sessions" (list_sessions a u.id))).session_id in
    let other = once (fun () -> ignore (ok "revoke" (there.tokens.revoke ~sid))) in
    let find_live ~sid ~hashed ~now = let found = here.tokens.find_live ~sid ~hashed ~now in other (); found in
    let resumed = login_with_token (accounts { here with tokens = { here.tokens with find_live } }) token in
    check "one session that is taken away while it is renewed" (is_dead resumed && ok "sessions" (list_sessions a u.id) = [])
  in
  let memory = Accounts_store.memory_store () and database = Accounts_store.Store.minimongo () and here, there, _ = F.two_servers () in
  List.iter on [ ("in memory", memory, memory); ("in a database", database, database); ("two servers", here, there) ]

let%test_unit "whoever changes the account stays signed in where they do it, with the cookie and the token that they have [budget 250ms: four accounts, each changed five times]" =
  let ok what = function Ok x -> x | Error e -> failwith (what ^ ": " ^ string_of_error e) in
  let on (store_name, (store : store)) ~validate_every_request =
    let make () = make ~secret:"accounts-test-secret" ~store ~password_hasher:F.hasher ~validate_every_request () in
    let a = make () and other_server = make () in
    let u = ok "create" (create_user a ~username:"ada" ~password:"one" ()) in
    let sign_in password = snd (ok "sign in" (login_with_password a (By_username "ada") ~password)) in
    let conn token = Conn.make (H.make_request ~meth:H.GET ~path:"/" ~headers:[ ("cookie", a.cookie ^ "=" ^ token) ] ()) in
    let is_in on token = user_id (paw on () (conn token)) = Some u.id in
    let sid token = (ok "session" (verify_session a token)).sid in
    let after what ~password change =
      let here = sign_in password and elsewhere = sign_in password in
      let check part holds = Hunt_unit.check (String.concat ": " [ store_name; what; part ]) holds in
      check "both are in" (is_in a here && is_in a elsewhere);
      let given = change ~current_sid:(sid here) in
      check "this one stays" (is_in a here && is_in other_server here && verify_token a here = Ok u.id);
      check "the other one is out" (not (is_in a elsewhere || is_in other_server elsewhere));
      let renewed = snd (ok "renew" (login_with_token a (Option.value given ~default:here))) in
      check "it goes on as the same session" (is_in a renewed && sid renewed = sid here);
      check "of which there is one" (List.length (ok "sessions" (list_sessions a u.id)) = 1)
    in
    after "a new password" ~password:"one" (fun ~current_sid ->
        ok "change" (change_password a ~current_sid u.id ~old_password:"one" ~new_password:"two"); None);
    after "signing out the others" ~password:"two" (fun ~current_sid -> ok "others" (logout_other_clients a ~current_sid u.id); None);
    after "the same with a new token" ~password:"two" (fun ~current_sid ->
        Some (snd (ok "others" (logout_other_clients_and_refresh a ~current_sid u.id))));
    after "a key less" ~password:"two" (fun ~current_sid ->
        let key = Result.get_ok (Identity.oauth ~provider:"github" ~subject:"ada") in
        ignore (store.identities.Identity.attach ~created_at:1. ~user_id:u.id key);
        ignore (ok "unlink" (unlink_identity a ~current_sid u.id key));
        None);
    let last = sign_in "two" in
    ignore (ok "suspend" (suspend_user a u.id));
    Hunt_unit.check (store_name ^ ": nobody stays whose account is closed") (not (is_in a last))
  in
  List.iter
    (fun validate_every_request ->
      List.iter (on ~validate_every_request) [ ("in memory", Accounts_store.memory_store ()); ("in a database", Accounts_store.Store.minimongo ()) ])
    [ false; true ]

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

let%test "revoke_session removes one session, leaves the others, and bumps no epoch" =
  let store = Accounts_store.memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:F.hasher () in
  match create_user a ~username:"ada" ~password:"pw" () with
  | Error _ -> false
  | Ok u -> (
    match
      (login_with_password a (By_username "ada") ~password:"pw", login_with_password a (By_username "ada") ~password:"pw")
    with
    | Ok (_, t1), Ok (_, t2) -> (
      match list_sessions a u.id with
      | Ok [ (s : session_info); _ ] -> (
        match revoke_session a ~user_id:u.id ~session_id:s.session_id with
        | Ok true ->
          let v1 = Result.is_ok (verify_token a t1) in
          let v2 = Result.is_ok (verify_token a t2) in
          (* exactly one token died; the other still authenticates *)
          v1 <> v2
          && (match list_sessions a u.id with Ok rest -> List.length rest = 1 | Error _ -> false)
          (* no epoch bump: the surviving token still RESUMES (resume re-checks auth_epoch) *)
          && Result.is_ok (login_with_token a (if v1 then t1 else t2))
        | _ -> false)
      | _ -> false)
    | _ -> false)

let%test_unit "a session stays the same one when it is renewed" =
  let ok what = function Ok x -> x | Error e -> failwith (what ^ ": " ^ string_of_error e) in
  let on (store_name, (store : store)) =
    let check what holds = Hunt_unit.check (store_name ^ ": " ^ what) holds in
    let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:F.hasher () in
    let u = ok "create" (create_user a ~username:"ada" ~password:"pw" ()) in
    let sign_in () = snd (ok "sign in" (login_with_password a (By_username "ada") ~password:"pw")) in
    let renew token = snd (ok "renew" (login_with_token a token)) in
    let sessions () = ok "sessions" (list_sessions a u.id) in
    let lives token = Result.is_ok (verify_token a token) in
    let long_ago : session_info =
      { session_id = "old"; user_id = "somebody"; created_at = 1.; expires_at = 2.; last_active_at = 1.; strategy = "password"; kept_epoch = None }
    in
    ignore (ok "an old row" (store.tokens.record long_ago ~hashed:"old"));
    let phone = sign_in () in
    check "a sign-in clears away what has expired, of everybody" (store.tokens.shorten ~hashed:"old" ~until:1. = Ok false);
    let listed = List.hd (sessions ()) in
    let laptop = sign_in () in
    let second = renew phone in
    let third = renew second and other_tab = renew phone in
    check "each device is in the list once" (List.length (sessions ()) = 2);
    let same (s : session_info) = s.session_id = listed.session_id in
    let now = List.find same (sessions ()) in
    check "with the time and the way of the sign-in" (now.created_at = listed.created_at && now.strategy = "password");
    check "all of its tokens are good for a while" (List.for_all lives [ phone; second; third; other_tab ]);
    check "it is signed out by the name that it had at first" (revoke_session a ~user_id:u.id ~session_id:listed.session_id = Ok true);
    check "with all of its tokens" (not (List.exists lives [ phone; second; third; other_tab ]));
    check "the other device stays" (lives laptop && List.length (sessions ()) = 1)
  in
  List.iter on [ ("in memory", Accounts_store.memory_store ()); ("in a database", Accounts_store.Store.minimongo ()) ]

let%test "revoke_session is scoped to the owner and refuses unknown ids" =
  let store = Accounts_store.memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:F.hasher () in
  match (create_user a ~username:"ada" ~password:"pw" (), create_user a ~username:"bob" ~password:"pw" ()) with
  | Ok ada, Ok bob -> (
    match (login_with_password a (By_username "ada") ~password:"pw", login_with_password a (By_username "bob") ~password:"pw") with
    | Ok (_, ada_token), Ok _ -> (
      match list_sessions a ada.id with
      | Ok [ (s : session_info) ] ->
        (* bob cannot revoke ada's session by id, and an unknown id is a no-op; ada's token survives *)
        revoke_session a ~user_id:bob.id ~session_id:s.session_id = Ok false
        && revoke_session a ~user_id:ada.id ~session_id:"no-such-sid" = Ok false
        && verify_token a ada_token = Ok ada.id
      | _ -> false)
    | _ -> false)
  | _ -> false

let%test_unit "a connection that stays open is asked of the store: whose session is over is nobody, though the cookie is still good" =
  let a = test_accounts () in
  let u = Result.get_ok (create_user a ~username:"ada" ~password:"pw" ()) in
  let _, token = Result.get_ok (finish_login a ~strategy:"password" u) in
  let by cookie_token = Conn.make (H.make_request ~meth:H.GET ~path:"/" ~headers:[ ("cookie", a.cookie ^ "=" ^ cookie_token) ] ()) in
  let session_id =
    match connects_as a (by token) with Some id, Some session_id when id = u.id -> session_id | _ -> Hunt_unit.fail "who opens it"
  in
  let lives () = session_lives a ~user_id:u.id ~session_id in
  Hunt_unit.check "nobody where nobody is signed in" (connects_as a (anonymous (by token)) = (None, None));
  let renewed = snd (Result.get_ok (login_with_token a token)) in
  Hunt_unit.check "it lives on with its next token" (lives () && snd (connects_as a (by renewed)) = Some session_id);
  ignore (revoke_session a ~user_id:u.id ~session_id);
  Hunt_unit.check "it is over" (not (lives ()) && connects_as a (by renewed) = (None, None));
  Hunt_unit.check "for a request as well" (user_id (paw a () (by renewed)) = None);
  let away = make ~secret:"accounts-test-secret" ~store:(Accounts_store.Store.unavailable "away") ~password_hasher:F.hasher () in
  Hunt_unit.check "nobody is sent away because the store cannot be asked" (session_lives away ~user_id:u.id ~session_id)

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

(* a passkey of somebody, and what the device answers that has it when it is asked *)
let%fixture device_ ?id user_id =
  let credential = F.passkey_credential ?id user_id in
  let key = X509.Private_key.generate `P256 and uses = ref 1 in
  let credential = { credential with public_key = X509.Private_key.public key } in
  let sha256 text = Digestif.SHA256.(to_raw_string (digest_string text)) and text s = Json.String s in
  let bytes s = text (Base64.encode_string ~alphabet:Base64.uri_safe_alphabet ~pad:false s) in
  let answer (asked : passkey_assertion_options) =
    incr uses;
    let client = Json.Obj [ ("type", text "webauthn.get"); ("challenge", text asked.assertion.challenge); ("origin", text "https://app.test") ] in
    let client = Json.to_string client and authenticator = Printf.sprintf "%s\001\000\000\000%c" (sha256 "app.test") (Char.chr !uses) in
    let signature = Result.get_ok (X509.Private_key.sign `SHA256 ~scheme:`ECDSA key (`Message (authenticator ^ sha256 client))) in
    Json.Obj
      [ ("id", text credential.id); ("rawId", text credential.id);
        ("response", Json.Obj [ ("clientDataJSON", bytes client); ("authenticatorData", bytes authenticator); ("signature", bytes signature) ]) ]
  in
  (credential, answer)

let%test_unit "a passkey that was taken out of an account neither signs in nor counts as the second factor [budget 250ms: real signatures]" =
  let rp = F.relying_party () and ok = Result.get_ok in
  let account kind store =
    let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:F.hasher () in
    let check what = Hunt_unit.check (kind ^ ": " ^ what) in
    let user name = ok (create_user a ~username:name ~password:"pw" ()) in
    let ada = user "ada" and eve = user "eve" in
    let whose finish answer = let asked = ok (begin_passkey_assertion a rp) in finish ~token:asked.assertion.token (answer asked) in
    let factor_of answer = Result.map (fun (v : mfa_verification) -> v.user_id) (whose (verify_passkey_factor a rp) answer) in
    let signs_in answer = Result.map (fun (l : identity_login) -> l.user.id) (whose (finish_passkey_assertion a rp) answer) in
    let is_of (u : user) answer = factor_of answer = Ok u.id && signs_in answer = Ok u.id in
    let is_nobodys answer = Result.is_error (factor_of answer) && Result.is_error (signs_in answer) in
    let phone, answer = device_ ~id:"phone" ada.id and laptop, still_there = device_ ~id:"laptop" ada.id in
    List.iter (fun c -> ignore (ok (register_passkey_credential a c))) [ phone; laptop ];
    check "it is hers" (is_of ada answer);
    ignore (ok (unlink_identity a ada.id (ok (Passkey.identity phone))));
    check "it is nobody's any more" (is_nobodys answer);
    check "nothing of it is left" (List.map (fun (c : Passkey.credential) -> c.id) (store.passkeys.Passkey.list ~user_id:ada.id ()) = [ "laptop" ]);
    ignore (ok (store.passkeys.insert phone));
    check "nor is one that was taken out when something was left" (is_nobodys answer);
    check "the other one is still hers" (is_of ada still_there);
    ignore (ok (merge_identities a ~from_user_id:ada.id ~into_user_id:eve.id));
    check "it goes along when two accounts become one" (is_of eve still_there)
  in
  account "in memory" (Accounts_store.memory_store ());
  account "in a database" (Accounts_store.Store.minimongo ())
