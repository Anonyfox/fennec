(* The accounts of this process: the store that the address of the database names, the one instance that the server, the console and
   the methods use, and its routes ([Wiring]) as the settings say. *)

open Accounts_base
module Store = Accounts_store.Store
module%fixture F = Accounts_fixtures

(* The cookie/token signing secret: the app's one secret ({!Paw.Secret}: [FENNEC_SECRET], or by its name of
   old [FENNEC_ACCOUNTS_SECRET], see [fennec/host/setup.ml]), used as-is so cookies signed before the rename keep verifying. Production
   requires it; it is resolved lazily (on first sign/verify, or at boot when the app declares accounts),
   so a production app that never touches accounts needs none. *)
let native_secret () = Paw.Secret.base ()

let native_store () =
  match Fennec_address.current () with
  | Missing why -> Store.unavailable why
  | At _ ->
    (* ONE backend-blind store over the MONGO_URL-selected engine (minimongo / embedded Burrow / mongod),
       opened by name on the ambient Eio switch {!Fennec.serve} installs at boot; indexes are ensured
       idempotently. Burrow now works exactly like the rest — no special case, no "not yet wired" gap. *)
    let store = Store.backend ~open_collection:(fun name -> Backend_dyn.collection ~name ()) () in
    Store.ensure_indexes store;
    store

(* The umbrella config the native singleton is built from. [start] sets it BEFORE [boot] forces
   [current ()] (that is the order {!Fennec.serve} uses), so the singleton picks up the configured
   cookie/path/lifetime/policy/password settings — fields that are immutable on [t] and so cannot be
   retrofitted after construction. Default is {!defaults} (today's behaviour: every feature off, all
   methods on). *)
let pending_config : config Atomic.t = Atomic.make defaults

(* Install the parts of the umbrella config that the singleton's MUTABLE state can carry after it is
   built: the password/email policy, the umbrella [settings] (read by {!Accounts_http.Wiring} for the
   route table + method gate), and — when [mail] is set — the email templates the password/email verbs
   and routes need. The immutable session/policy fields are applied at construction in [make_native]. *)
let apply_settings t (cfg : config) =
  t.config <- cfg.password;
  t.settings <- cfg;
  match cfg.mail with
  | None -> ()
  | Some m ->
    let tpls =
      match m.templates with
      | Some tpls -> tpls
      | None -> Mailer.default ?site_name:m.site_name ~from:(Fennec_mail.Address.of_string m.from) ()
    in
    set_email_templates t tpls

let make_native () =
  let cfg = Atomic.get pending_config in
  let s = cfg.session in
  let t =
    make_lazy ~secret:(lazy (native_secret ())) ~store:(native_store ()) ~password_hasher:(password_hasher ())
      ?policy:cfg.rbac ~cookie:s.cookie ~path:s.path ~lifetime:s.lifetime
      ~validate_every_request:s.validate_every_request ~config:cfg.password ()
  in
  apply_settings t cfg;
  t

let current () =
  match Atomic.get native with
  | Some t -> t
  | None ->
    let t = make_native () in
    if Atomic.compare_and_set native None (Some t) then t else Option.get (Atomic.get native)

(* Apply the umbrella config to the process-native instance and auto-wire what it implies. Sets the
   pending config so a not-yet-built singleton is constructed from it; if the singleton is ALREADY
   built, applies the mutable parts in place (cookie/path/lifetime/policy can no longer change — those
   are construction-time). With the default {!defaults} this is a no-op over today's behaviour. *)
(* an app that DECLARES accounts ([Accounts.declare], applied by [start] at boot) resolves its secret at
   boot, so a production deploy missing [FENNEC_SECRET] fails at once, not on a first login *)
let declared = Atomic.make false

let start ?config () =
  if Option.is_some config then Atomic.set declared true;
  let config = Option.value config ~default:defaults in
  Atomic.set pending_config config;
  match Atomic.get native with Some t -> apply_settings t config | None -> ()

(* ---- the config -> auto-wire seam ----------------------------------------------------------------

   [Wiring] folds the umbrella {!Accounts_types.config} held on the instance into the two things the
   framework already auto-wires: a [Paw.t] route table (consulted by {!native_paw} / {!boot}) and the
   set of DDP method names to register (consulted by the pulse server via {!method_enabled}). It is
   pure data → routes; nothing here weakens a default security posture — the enumeration guard, the
   throttle, and the verified-email gate live in the engine and apply to every wired route. The config
   only turns OPTIONAL features on: the password/email routes (when [mail] is set), the passkey routes
   (when [passkeys] is set), the SCIM battery (when [orgs.scim_prefix] is set), [GET <me_path>] (when
   set), and the authorize/callback routes for each listed provider.

   With the zero-config {!defaults} the derived table is EMPTY — so [native_paw] is exactly today's
   identity paw and the full method set stays registered. An app opts into routes by naming features. *)
module Wiring = struct
  (* join a prefix and a sub-path into one clean route path ("/auth" + "password/reset"). *)
  let join prefix sub =
    let prefix = if String.length prefix > 1 && String.ends_with ~suffix:"/" prefix then String.sub prefix 0 (String.length prefix - 1) else prefix in
    let sub = if String.length sub > 0 && sub.[0] = '/' then String.sub sub 1 (String.length sub - 1) else sub in
    if sub = "" then prefix else prefix ^ "/" ^ sub

  (* the password + email routes, mounted only when [mail] is configured. The request endpoints reuse
     the high-level send verbs (issue + deliver via the installed templates, non-enumerating); the
     consume endpoints reuse the MFA-aware [*_paw] completion constructors. Success lands on the app
     root; failures bounce back under the auth prefix — an app overrides the layout with the explicit
     [*_paw] constructors when it wants its own URLs. *)
  let mail_routes t (r : routes_config) : Paw.t list =
    let p sub = join r.auth_prefix sub in
    let success = "/" and error = join r.auth_prefix "error" in
    let mfa_required = join r.auth_prefix "mfa" in
    (* the emailed action links MUST target the same paths the consume routes are mounted on (under
       [auth_prefix]); the default [send_*_email] link points at the standalone defaults (/reset-password,
       /verify-email, /enroll-account), which are NOT mounted here — so the link would 404. Build each
       [~link] from the mount path instead. *)
    let reset_link = default_link (p "password/reset") and verify_link = default_link (p "email/verify") in
    let login_link = default_link (p "email/login-link") and allow_signup = not t.config.forbid_client_account_creation in
    let mail template (to_ : Email.binding) url =
      Result.iter_error failwith (deliver t template ~email:(Email.address_to_string to_.email) ~url)
    in
    [
      (* a password for the one that has forgotten it: whether there is an account is not said *)
      Paw.Route.post (p "password/reset-request") (fun c ->
          match Conn.param c "email" with
          | None -> Conn.redirect c error
          | Some email ->
            on_request t c ~success ~account:(By_email email) @@ fun ~success ->
            tell_unless_sent (send_reset_password_email t ~link:reset_link email); Conn.redirect c success);
      password_reset_paw t ~mfa_required ~path:(p "password/reset") ~success ~error ();
      enrollment_paw t ~mfa_required ~path:(p "password/enroll") ~success ~error ();
      (* the address of whoever is signed in *)
      Paw.Route.post (p "email/verify-request") (fun c ->
          match user_id c with
          | None -> Conn.redirect c error
          | Some uid ->
            on_request t c ~success ~account:(By_id uid) @@ fun ~success ->
            tell_unless_sent (send_verification_email t ~link:verify_link uid); Conn.redirect c success);
      email_verification_paw t ~mfa_required ~path:(p "email/verify") ~success ~error ();
      (* to sign in without a password: by a link that is opened, or a code that is typed in *)
      email_login_link_request_paw t ~path:(p "email/login-link-request") ~success ~error ()
        ~send:(fun (sent : Email.issued) -> mail (fun m -> m.Mailer.login_link) sent.binding (login_link ~token:(Challenge.token_to_string sent.token)));
      email_login_link_paw t ~allow_signup ~mfa_required ~path:(p "email/login-link") ~success ~error ();
      email_otp_request_paw t ~path:(p "email/otp-request") ~success ~error ()
        ~send:(fun (sent : Email.otp) -> mail (fun m -> m.Mailer.login_code) sent.binding sent.code);
      email_otp_paw t ~allow_signup ~mfa_required ~path:(p "email/otp") ~success ~error ();
    ]

  (* the passkey registration/assertion JSON routes, mounted only when [passkeys] is configured. *)
  let passkey_routes t (rp : Passkey.relying_party) (r : routes_config) : Paw.t list =
    let p sub = join r.auth_prefix sub in
    [
      passkey_registration_options_paw t rp ~path:(p "passkey/register/options") ();
      passkey_registration_finish_paw t rp ~path:(p "passkey/register") ();
      passkey_assertion_options_paw t rp ~path:(p "passkey/login/options") ();
      passkey_assertion_finish_paw t rp ~path:(p "passkey/login") ();
      mfa_passkey_assertion_options_paw t rp ~path:(p "passkey/mfa/options") ();
      mfa_passkey_assertion_finish_paw t rp ~path:(p "passkey/mfa") ();
    ]

  (* one provider's authorize + callback routes under [<prefix>/<id>] + [<prefix>/<id>/callback]. *)
  let provider_routes t (r : routes_config) (provider : external_identity provider) : Paw.t list =
    let p sub = join r.auth_prefix sub in
    match provider with
    | OAuth_provider { provider = pr; exchange; link_verified_email; role_map; success; error } ->
      let id = pr.OAuth.name in
      [
        oauth_authorize_paw t ~path:(p id) ~error pr ();
        oauth_callback_paw t ~link_verified_email ?role_map ~path:(p (id ^ "/callback")) ~success ~error pr ~exchange ();
      ]
    | Oidc_provider { connection; exchange; link_verified_email; role_map; success; error } ->
      let id = connection.Oidc.id in
      [
        oidc_authorize_paw t ~path:(p id) ~error connection ();
        oidc_callback_paw t ~link_verified_email ?role_map ~path:(p (id ^ "/callback")) ~success ~error connection ~exchange ();
      ]
    | Saml_provider { connection; trusted_keys; signing_key; role_map; success; error } ->
      let id = connection.Saml.id in
      [
        saml_authorize_paw t ?signing_key ~path:(p id) ~error connection ();
        saml_callback_paw t ?role_map ~path:(p (id ^ "/callback")) ~success ~error connection ~trusted_keys ();
      ]

  (* the full derived route list for an instance, in mount order. Empty for the zero-config default. *)
  let route_list t : Paw.t list =
    let cfg = t.settings in
    let r = cfg.routes in
    List.concat
      [
        (match cfg.mail with Some _ -> mail_routes t r | None -> []);
        (match cfg.passkeys with Some pk -> passkey_routes t pk.relying_party r | None -> []);
        (match cfg.orgs with Some { scim_prefix = Some prefix } -> [ scim_paw t ~prefix () ] | _ -> []);
        (match r.me_path with Some path -> [ Accounts_session.session_paw t ~path () ] | None -> []);
        List.concat_map (provider_routes t r) cfg.providers;
      ]

  (* the derived routes as one paw (first to answer wins; declines when none match). *)
  let routes t : Paw.t = Paw.seq (route_list t)

  (* the DDP method gate: today every built-in method is on. The umbrella config does not yet carry a
     method allow-list (no clean field maps to it — see the report), so this is constant [true]; the
     pulse server consults it so the gate is already in place for a later narrowing pass. *)
  let method_enabled (_t : t) (_name : string) : bool = true
end

(* an instance whose umbrella [settings] is [cfg] (test_accounts builds with [defaults]). *)
let%fixture wired_ cfg = let a = test_accounts () in a.settings <- cfg; a

(* the method gate is currently "every method on" — the default path keeps the full DDP method set. *)
let%test "Wiring.method_enabled: every built-in method is enabled by default" =
  let a = wired_ defaults in
  List.for_all (Wiring.method_enabled a)
    [ "createUser"; "currentUser"; "login"; "logout"; "logoutOtherClients"; "changePassword";
      "resetPassword"; "verifyEmail"; "enrollAccount"; "completeLoginStepUp"; "forgotPassword"; "requestLoginToken" ]

(* is [req] answered by the config-derived route table? (an unmounted path falls through Paw.seq [] →
   404; every mounted accounts route answers with a redirect / JSON / 401, never a 404). *)
let%fixture route_mounted_ a req = (Paw.run (Wiring.routes a) req).H.status <> 404

let%fixture get_ path = H.make_request ~meth:H.GET ~path ()
let%fixture post_ path = H.make_request ~meth:H.POST ~path ~headers:[ ("content-type", "application/x-www-form-urlencoded") ] ~body:"" ()

let%test "Wiring: an OIDC + a SAML provider each mount their own authorize + callback" =
  let oidc = Oidc_provider { connection = F.oidc_connection (); exchange = (fun _ ~code:_ -> Error (Login_rejected "stub")); link_verified_email = true; role_map = None; success = "/"; error = "/auth/error" } in
  let saml = Saml_provider { connection = F.saml_connection (); trusted_keys = []; signing_key = None; role_map = None; success = "/"; error = "/auth/error" } in
  let a = wired_ { defaults with providers = [ oidc; saml ] } in
  route_mounted_ a (get_ "/auth/main")
  && route_mounted_ a (get_ "/auth/main/callback")
  && route_mounted_ a (get_ "/auth/okta")
  && route_mounted_ a (post_ "/auth/okta/callback")

(* the canonical probe paths per feature, under the default "/auth" prefix *)
let%fixture mail_probe_ () = post_ "/auth/password/reset-request"

let%test "Wiring: a custom auth_prefix relocates the derived routes" =
  let a = wired_ { defaults with mail = Some { from = "no-reply@acme.test"; site_name = None; templates = None }; routes = { auth_prefix = "/identity"; me_path = None } } in
  route_mounted_ a (post_ "/identity/password/reset-request")
  (* the default "/auth" location is now empty *)
  && (not (route_mounted_ a (mail_probe_ ())))

let%fixture passkey_probe_ () = get_ "/auth/passkey/login/options"
let%fixture scim_probe_ () = get_ "/scim/v2/ServiceProviderConfig"

let%test "Wiring: passkeys config mounts the passkey routes and not the mail routes" =
  let a = wired_ { defaults with passkeys = Some { relying_party = F.relying_party () } } in
  route_mounted_ a (passkey_probe_ ())
  && route_mounted_ a (get_ "/auth/passkey/register/options")
  && route_mounted_ a (get_ "/auth/passkey/mfa/options")
  && (not (route_mounted_ a (mail_probe_ ())))
  && (not (route_mounted_ a (scim_probe_ ())))

let%test "Wiring: orgs.scim_prefix mounts the SCIM battery at that prefix" =
  let a = wired_ { defaults with orgs = Some { scim_prefix = Some "/scim/v2" } } in
  route_mounted_ a (scim_probe_ ())
  && route_mounted_ a (get_ "/scim/v2/Users")
  (* not at the default-ish other prefix; not the mail/passkey routes *)
  && (not (route_mounted_ a (get_ "/scim/ServiceProviderConfig")))
  && (not (route_mounted_ a (mail_probe_ ())))

let%fixture me_probe_ () = get_ "/me"

let%test "Wiring: me_path mounts GET <me_path> only when set" =
  let off = wired_ defaults in
  let on = wired_ { defaults with routes = { defaults.routes with me_path = Some "/me" } } in
  (not (route_mounted_ off (me_probe_ ()))) && route_mounted_ on (me_probe_ ())

let%fixture oauth_authorize_probe_ () = get_ "/auth/github"

let%test "Wiring: zero-config derives an EMPTY route table (today's behaviour preserved)" =
  let a = wired_ defaults in
  (not (route_mounted_ a (mail_probe_ ())))
  && (not (route_mounted_ a (passkey_probe_ ())))
  && (not (route_mounted_ a (scim_probe_ ())))
  && (not (route_mounted_ a (me_probe_ ())))
  && (not (route_mounted_ a (oauth_authorize_probe_ ())))
  (* the empty derived paw declines every path *)
  && (Paw.run (Wiring.routes a) (get_ "/anything")).H.status = 404

let%test "Wiring: mail config mounts the password/email routes and nothing else" =
  let a = wired_ { defaults with mail = Some { from = "no-reply@acme.test"; site_name = Some "Acme"; templates = None } } in
  route_mounted_ a (mail_probe_ ())
  && route_mounted_ a (post_ "/auth/email/otp-request")
  && route_mounted_ a (get_ "/auth/email/verify")
  && (not (route_mounted_ a (passkey_probe_ ())))
  && (not (route_mounted_ a (scim_probe_ ())))
  && (not (route_mounted_ a (oauth_authorize_probe_ ())))

let%fixture oauth_callback_probe_ () = get_ "/auth/github/callback"

let%test "Wiring: an OAuth provider mounts authorize + callback under <prefix>/<id>" =
  let provider =
    OAuth_provider
      { provider = F.oauth_provider (); exchange = (fun _ ~code:_ -> Error (Login_rejected "stub")); link_verified_email = true; role_map = None; success = "/"; error = "/auth/error" }
  in
  let a = wired_ { defaults with providers = [ provider ] } in
  route_mounted_ a (oauth_authorize_probe_ ())
  && route_mounted_ a (oauth_callback_probe_ ())
  (* a provider does NOT pull in the mail/passkey/scim routes *)
  && (not (route_mounted_ a (mail_probe_ ())))
  && (not (route_mounted_ a (passkey_probe_ ())))

let%test "Wiring: a narrowed config (mail only) omits passkey/scim/provider routes" =
  let a = wired_ { defaults with mail = Some { from = "no-reply@acme.test"; site_name = None; templates = None } } in
  route_mounted_ a (mail_probe_ ())
  && (not (route_mounted_ a (passkey_probe_ ())))
  && (not (route_mounted_ a (scim_probe_ ())))
  && (not (route_mounted_ a (oauth_authorize_probe_ ())))
  && (not (route_mounted_ a (oauth_callback_probe_ ())))

let native_paw () : Paw.t =
 fun c ->
  let t = current () in
  (* today's identity paw FIRST (assigns user_id), THEN the config-derived routes (which read user_id).
     With the zero-config default [Wiring.routes] is the empty paw, so this is byte-identical to the
     old [paw (current ()) () c]. *)
  Paw.seq [ paw t (); Wiring.routes t ] c

(* Eagerly build the (memoized) native store at boot — inside {!Fennec.serve}'s switch, after the data
   layer's ambient switch is installed — so the engine opens and indexes are ensured BEFORE the first
   request, not lazily on it. Accounts stays incremental opt-in: an app that never authenticates pays only
   this one build, and with no MONGO_URL the store is the no-op {!Store.unavailable} — a request without a
   session cookie simply has [user_id = None]. *)
let boot () =
  let t = current () in
  if Atomic.get declared then ignore (signing_secret t)

(* The auto-wired email routes must build links that point at the SAME path Wiring mounts the consume
   route on. Pre-fix, [mail_routes] called the send verbs WITHOUT [~link], so the email pointed at the
   DEFAULT path (e.g. /reset-password) while the consume route is mounted under <auth_prefix>
   (/auth/password/reset) — the link 404'd. These guards drive the request routes end-to-end, pull the
   action URL out of the delivered email, and assert its path is exactly the mounted consume route (and
   that the route table actually answers there). They FAIL on the pre-fix wiring (default path ≠ mount).

   The link extractor reads the URL from the rendered text body and strips the query. *)
let%fixture wired_with_mail_ () =
  let a = make ~secret:"accounts-test-secret-wiring-mail" ~store:(Accounts_store.memory_store ()) ~password_hasher:F.hasher () in
  a.settings <- { defaults with mail = Some { from = "no-reply@acme.test"; site_name = Some "Acme"; templates = None } };
  set_email_templates a (Mailer.default ~site_name:"Acme" ~from:(Fennec_mail.Address.v "no-reply@acme.test") ());
  a

let%fixture link_path_in_ (m : Fennec_mail.t) =
  (* find the first http(s) URL in the body and return its path component (no scheme/host, no query) *)
  let body = Option.value m.Fennec_mail.text ~default:"" in
  let n = String.length body in
  let rec find_http i = if i + 4 > n then None else if String.sub body i 4 = "http" then Some i else find_http (i + 1) in
  match find_http 0 with
  | None -> None
  | Some start ->
    let stop = ref start in
    while !stop < n && (match body.[!stop] with ' ' | '\n' | '\r' | '\t' | '"' | '<' | '>' -> false | _ -> true) do incr stop done;
    let url = String.sub body start (!stop - start) in
    (* strip scheme://host *)
    let after_scheme = match String.index_opt url ':' with Some i when i + 3 <= String.length url -> i + 3 | _ -> 0 in
    let path_start = match String.index_from_opt url after_scheme '/' with Some i -> i | None -> String.length url in
    let path_and_query = String.sub url path_start (String.length url - path_start) in
    Some (match String.index_opt path_and_query '?' with Some i -> String.sub path_and_query 0 i | None -> path_and_query)

let%test "Wiring: the password-reset email links to the MOUNTED consume route, not the default path" =
  let tr, sent = Fennec_mail.capture () in
  Fennec_mail.set_transport tr;
  let a = wired_with_mail_ () in
  let _ = create_user a ~username:"ada" ~email:"ada@example.com" ~password:"pw" () in
  let _ = Paw.run (Wiring.routes a) (F.post_form "/auth/password/reset-request" "email=ada@example.com") in
  match sent () with
  | [ m ] -> (
    match link_path_in_ m with
    | Some path -> path = "/auth/password/reset" && route_mounted_ a (post_ path)
    | None -> false)
  | _ -> false

let%test "Wiring: the email-verification email links to the MOUNTED consume route, not the default path" =
  let tr, sent = Fennec_mail.capture () in
  Fennec_mail.set_transport tr;
  let a = wired_with_mail_ () in
  match create_user a ~username:"ada" ~email:"ada@example.com" ~password:"pw" () with
  | Error _ -> false
  | Ok _ ->
    (* the verify-request route reads [user_id c], so run it behind the identity paw with the user's
       login cookie attached (exactly the native_paw composition: [paw a (); Wiring.routes a]). *)
    let token = match login_with_password a (By_username "ada") ~password:"pw" with Ok (_, t) -> t | Error _ -> "" in
    let req =
      H.make_request ~meth:H.POST ~path:"/auth/email/verify-request"
        ~headers:[ ("content-type", "application/x-www-form-urlencoded"); ("Cookie", a.cookie ^ "=" ^ token) ]
        ~body:"" ()
    in
    let _ = Paw.run (Paw.seq [ paw a (); Wiring.routes a ]) req in
    (match sent () with
    | [ m ] -> (
      match link_path_in_ m with
      | Some path -> path = "/auth/email/verify" && route_mounted_ a (get_ path)
      | None -> false)
    | _ -> false)

(* the defaults value + sub-record round-trips: a one-field override leaves everything else at the
   secure/empty defaults, and [default_config] still aliases [defaults.password]. *)
let%test "defaults: zero-config is all-off with secure password defaults" =
  defaults.mail = None && defaults.passkeys = None && defaults.orgs = None && defaults.rbac = None
  && defaults.providers = []
  && defaults.routes.auth_prefix = "/auth"
  && defaults.routes.me_path = None
  && defaults.session.cookie = "_fennec_login"
  && defaults.session.lifetime = 86_400.
  && defaults.password.ambiguous_error_messages = true
  && defaults.password == default_config

let%test "defaults: a one-field override is a one-liner that leaves the rest at defaults" =
  let cfg = { defaults with mail = Some { from = "x@y.z"; site_name = Some "Acme"; templates = None } } in
  cfg.passkeys = None && cfg.orgs = None && cfg.providers = []
  && cfg.session = defaults.session
  && cfg.password = defaults.password
  && (match cfg.mail with Some m -> m.from = "x@y.z" && m.site_name = Some "Acme" | None -> false)
