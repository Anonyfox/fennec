(* accounts_runtime.ml — the engine INSTANCE plumbing that both the lifecycle and login layers
   sit on, factored out to break their mutual recursion: [make]/[configure]/[native], the
   mailer-templates re-export, the registration + running of the hook families
   (validate_login/create_user/login/logout/login_failure/before_external_login), the audit
   sink (append_audit/record_audit), and the ONE canonical strategy->audit-kind / strategy->
   mechanism mapping. Carved verbatim from accounts_base.ml. *)

open Accounts_types
open Accounts_secrets
module%fixture F = Accounts_fixtures

(* A development build never throttles this machine's own sign-ins: every tab, test suite and console
   shares the loopback address, and nothing on the machine is guessing passwords. Production charges
   loopback like anyone (behind a proxy, every request may arrive from it). *)
let dev_loopback ip = Paw.Setting.is_dev () && (ip = "127.0.0.1" || ip = "::1")

(* What ends here is over for the next request, not half a minute later. *)
let watched alive (tokens : token_store) =
  let ending is_over work = let result = work () in Accounts_alive.forget alive is_over; result in
  {
    tokens with
    revoke = (fun ~sid -> ending (fun ~sid:other ~uid:_ -> other = sid) (fun () -> tokens.revoke ~sid));
    revoke_user = (fun user ?keep () -> ending (fun ~sid ~uid -> uid = user && Some sid <> keep) (fun () -> tokens.revoke_user user ?keep ()));
  }

(* [make_lazy] takes the secret as a thunk (the native singleton's: resolved on first use, see
   {!Accounts_native}); [make] is the eager, validated public form *)
let make_lazy ~secret ~store ?password_hasher ?password_policy ?(policy = Roles.policy []) ?(cookie = "_fennec_login")
    ?(path = "/") ?(lifetime = 86400.) ?(validate_every_request = false) ?(config = default_config) ?rate_limit () =
  if lifetime <= 0. then invalid_arg "Fennec.Accounts.make: ~lifetime must be positive";
  let alive = Accounts_alive.make () in
  {
    secret;
    store = { store with tokens = watched alive store.tokens };
    alive;
    password_hasher;
    nobodys_password = Atomic.make None;
    password_policy;
    policy;
    cookie;
    path;
    lifetime;
    validate_every_request;
    config;
    settings = defaults;
    email_templates = None;
    validate_login_hooks = [];
    create_user_hooks = [];
    login_hooks = [];
    logout_hooks = [];
    login_failure_hooks = [];
    before_external_login_hooks = [];
    strategies = Hashtbl.create 8;
    (* default: Meteor's 5 attempts / 10 s, keyed by IP and account for login and by IP for createUser *)
    rate_limit = (match rate_limit with Some r -> r | None -> Throttle.make ~exempt:dev_loopback ());
  }

let make ~secret =
  if String.length secret < 16 then
    invalid_arg
      (Printf.sprintf "Fennec.Accounts.make: ~secret must be at least 16 bytes (got %d)" (String.length secret));
  make_lazy ~secret:(Burrow_core.Once.make (fun () -> secret))

let native : t option Atomic.t = Atomic.make None

(* Set the authentication policy after construction — the mutable twin of Meteor's [Accounts.config]; an
   app configures the framework-native instance ([current ()]) once in its startup. *)
let configure t cfg = t.config <- cfg

(* The CLIENT-FACING rendering of an engine error. Identical to {!string_of_error} EXCEPT for
   [Store_error], whose payload is raw driver text ([Printexc.to_string] of a Mongo/Burrow exception):
   that detail is for operators, not clients, so it is logged to stderr and the wire sees a fixed generic
   message. Every other error stays verbose (they are app-meaningful: bad password, duplicate email, …).
   The internal [error] value is unchanged — server-side code, hooks, and the audit log still see the real
   reason via {!string_of_error}; this redaction applies only where the message crosses to a DDP/HTTP
   client. *)
let client_message = function
  | Store_error detail ->
    Printf.eprintf "[accounts] store error (redacted from client): %s\n%!" detail;
    "internal error"
  | e -> string_of_error e

(* The account-email templates (Meteor's Accounts.emailTemplates), used by the [send_*_email] verbs. None
   until {!set_email_templates}; the verbs then need only a [from] + [site_name] to deliver via the ambient
   {!Fennec_mail} transport. *)
module Mailer = Accounts_mailer

let%fixture test_accounts () = make ~secret:"accounts-test-secret" ~store:(Accounts_store.memory_store ()) ~password_hasher:F.hasher ()

let%test "mfa seal round-trips; a non-sealed or tampered secret fails closed (no plaintext trust)" =
  let t = test_accounts () in
  let sealed = seal_mfa_secret t "S3CRET-totp" in
  let roundtrips = unseal_mfa_secret t sealed = Some "S3CRET-totp" in
  (* a raw, never-sealed value is REJECTED rather than trusted as plaintext *)
  let raw_rejected = unseal_mfa_secret t "S3CRET-totp" = None in
  (* a tampered MAC is rejected *)
  let tamper_rejected =
    match String.split_on_char '.' sealed with
    | [ v; n; c; _mac ] -> unseal_mfa_secret t (String.concat "." [ v; n; c; "AAAA" ]) = None
    | _ -> false
  in
  roundtrips && raw_rejected && tamper_rejected

let set_email_templates t tpls = t.email_templates <- Some tpls

let validate_login_attempt t f = t.validate_login_hooks <- f :: t.validate_login_hooks
let on_create_user t f = t.create_user_hooks <- f :: t.create_user_hooks
let on_login t f = t.login_hooks <- f :: t.login_hooks
let on_logout t f = t.logout_hooks <- f :: t.logout_hooks
let on_login_failure t f = t.login_failure_hooks <- f :: t.login_failure_hooks
let before_external_login t f = t.before_external_login_hooks <- f :: t.before_external_login_hooks
let register_strategy t s =
  if String.trim s.name = "" then invalid_arg "Fennec.Accounts.register_strategy: strategy name cannot be blank";
  Hashtbl.replace t.strategies s.name s

let%test "blank strategy names are rejected at registration" =
  let a = test_accounts () in
  match register_strategy a { name = " "; login = (fun ~credentials:_ -> Error Invalid_token) } with
  | () -> false
  | exception Invalid_argument _ -> true

let run_create_hooks t user =
  List.fold_left
    (fun acc hook ->
      match acc with
      | Error _ as e -> e
      | Ok u -> ( match hook u with Ok u -> Ok u | Error reason -> Error (Login_rejected reason)))
    (Ok user) (List.rev t.create_user_hooks)

let run_login_hooks t attempt =
  List.fold_left
    (fun acc hook ->
      match acc with
      | Error _ as e -> e
      | Ok () -> ( match hook attempt with Ok () -> Ok () | Error reason -> Error (Login_rejected reason)))
    (Ok ()) (List.rev t.validate_login_hooks)

let observe_login t u = List.iter (fun f -> f u) (List.rev t.login_hooks)
let observe_logout t uid = List.iter (fun f -> f uid) (List.rev t.logout_hooks)

(* fire the on_login_failure hooks with the rejected attempt (allowed = false) — the reactable twin of the
   audit Login_failure record, so an app can lock out / alert without scraping the audit log *)
let observe_login_failure t attempt = List.iter (fun f -> f attempt) (List.rev t.login_failure_hooks)

(* ---- the single source for strategy -> audit-kind / mechanism, + the audit sink ---- *)
let mechanism_of_strategy strategy =
  match String.lowercase_ascii (String.trim strategy) with
  | "password" | "createuser" | "resetpassword" -> Some Audit.Password
  | "verifyemail" | "email" | "email_otp" -> Some Audit.Email
  | "oauth" -> Some (Audit.OAuth "oauth")
  | "oidc" -> Some (Audit.Oidc "oidc")
  | "saml" -> Some (Audit.Saml "saml")
  | "passkey" -> Some Audit.Passkey
  | "resume" -> Some Audit.Token
  | _ -> None

let login_audit_kind strategy =
  match String.lowercase_ascii (String.trim strategy) with
  | "resume" -> Audit.Token_resume
  | "resetpassword" -> Audit.Password_reset
  | "verifyemail" -> Audit.Email_verification
  | "email" | "email_otp" -> Audit.Email_login
  | "passkey" -> Audit.Passkey_assertion
  | "oidc" -> Audit.Oidc_callback
  | "saml" -> Audit.Saml_callback
  | "oauth" -> Audit.OAuth_callback
  | _ -> Audit.Login

let rec append_audit ?(attempts = 3) t event =
  match Audit.append t.store.audit event with
  | Ok () -> ()
  | Error _ when attempts > 1 ->
    let event = { event with Audit.id = random_id () } in
    append_audit ~attempts:(attempts - 1) t event
  | Error _ -> ()

let record_audit ?target_user_id ?org_id ?mechanism ?connection_id ?request ?(metadata = []) ?at t kind actor
    outcome =
  let at = Option.value at ~default:(now ()) in
  Audit.event ?target_user_id ?org_id ?mechanism ?connection_id ?request ~metadata ~id:(random_id ())
    ~at kind actor outcome
  |> append_audit t
