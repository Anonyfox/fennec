(* accounts_methods.ml — the DDP method surface. The [Methods] functor builds the wire handlers
   (login / createUser / logout / resetPassword / verifyEmail / enrollAccount / completeLoginStepUp /
   forgotPassword / requestLoginToken / changePassword / logoutOtherClients / currentUser) over the
   engine, including the brute-force throttle, the enumeration guard, and the password/MFA step-up
   paths — all moved VERBATIM from accounts.ml. [fennec.pulse.server] instantiates
   [Accounts.Methods(R)]; the facade re-exports this functor at that same path with a byte-identical
   [R] parameter signature, so the server compiles untouched.

   The small DDP-shaped (de)serialization helpers the handlers need — [selector_of_bson],
   [selector_rate_key], [user_doc], [ddp_session_doc] — live here too: they are method support,
   distinct from the richer HTTP [session_doc] / [public_user_to_doc] that stay in the facade. (The
   trivial [opt_bson] is shared from {!Accounts_types}, reached via [open Accounts_base].)

   The inline [let%test] blocks exercising these handlers ride along (the house rule): they drive the
   functor through [Test_methods = Methods(Test_methods_runtime)] and so are colocated with it. The
   shared in-memory fixture they build on ([test_accounts], [Store.minimongo], [test_active_totp], …)
   lives one layer down in {!Accounts_native}, which this module opens. *)

open Accounts_base
open Accounts_native

(* [opt_bson] (None -> Bson.null) is defined once in Accounts_types and reaches here via
   [open Accounts_base]. *)

let selector_of_bson = function
  | Bson.String s when String.trim s <> "" -> Ok (By_username s)
  | Bson.String _ -> Error "login selector cannot be blank"
  | Bson.Document _ as d -> (
    match (doc_get_string d "id", doc_get_string d "email", doc_get_string d "username") with
    | Some id, _, _ when String.trim id <> "" -> Ok (By_id id)
    | _, Some email, _ when String.trim email <> "" -> Ok (By_email email)
    | _, _, Some username when String.trim username <> "" -> Ok (By_username username)
    | _ -> Error "login selector expects id, email, or username")
  | _ -> Error "login selector expects a string or document"

(* a stable per-account rate-limit key from a login selector. Normalized so the same account hashes
   identically whether addressed by raw or mixed-case email/username, and namespaced so an id, an
   email and a username can never collide. Derived WITHOUT touching the store, so the throttle keys
   on what the client asked for — not on whether that account exists (no enumeration oracle). *)
let user_doc (u : user) =
  Bson.doc
    [
      ("id", Bson.str u.id);
      ("username", (match u.username with Some s -> Bson.str s | None -> Bson.Null));
      ( "emails",
        Bson.array
          (List.map
             (fun e -> Bson.doc [ ("address", Bson.str e.address); ("verified", Bson.bool e.verified) ])
             u.emails) );
      ("roles", Bson.array (List.map (fun role -> Bson.str (Roles.Role.name role)) u.roles));
      ("createdAt", Bson.float u.created_at);
      ("updatedAt", Bson.float u.updated_at);
    ]

let ddp_session_doc t user_id =
  let doc user =
    Bson.doc
      [
        ("userId", opt_bson (Option.map (fun user -> Bson.str user.id) user));
        ("user", opt_bson (Option.map user_doc user));
        ("authContext", Bson.Null);
        ("assurance", Bson.Null);
        ("org", Bson.Null);
      ]
  in
  match user_id with
  | None -> Ok (doc None)
  | Some uid -> Result.map (fun user -> doc (Some user)) (find_required_user t uid)

module Methods (R : sig
  type doc = Bson.t
  type invocation = { user_id : string option; remote_ip : string option; is_simulation : bool; login_session : string option; set_user_id : ?login_session:string -> string option -> unit }
  exception Error of { code : string; reason : string }
  val methods : (string * (invocation -> doc list -> doc)) list -> unit
end) =
struct
  type invocation = R.invocation

  let bad_request reason = raise (R.Error { code = "400"; reason })
  let forbidden reason = raise (R.Error { code = "403"; reason })

  (* a brute-force throttle hit: DDP error code ["429"] (Meteor's 'too-many-requests'), with the
     retry window in the reason so a client can back off intelligently. Deliberately uniform whether
     or not the account exists — it pairs with the enumeration timing defense, not against it. *)
  let too_many retry =
    raise
      (R.Error
         {
           code = "429";
           reason =
             Printf.sprintf "Too many attempts. Please try again in %d second%s." retry
               (if retry = 1 then "" else "s");
         })

  let register t =
    (* charge one attempt before doing any store work, so a throttled caller costs nothing past the
       bucket check; keys on the client IP (from the invocation) and the normalized selector *)
    let throttle_login inv selector =
      match Throttle.login_allowed t.rate_limit ~ip:inv.R.remote_ip ~account:(selector_rate_key selector) with
      | Ok () -> ()
      | Error retry -> too_many retry
    in
    let throttle_mail inv email =
      match Throttle.mail_allowed t.rate_limit ~ip:inv.R.remote_ip ~account:(selector_rate_key (By_email email)) with
      | Ok () -> ()
      | Error retry -> too_many retry
    in
    let throttle_create_user inv =
      match Throttle.create_user_allowed t.rate_limit ~ip:inv.R.remote_ip with
      | Ok () -> ()
      | Error retry -> too_many retry
    in
    let throttle_step_up inv token =
      (* whoever tries codes for many accounts from one address; for the one account they are counted where they are looked at *)
      match Throttle.login_allowed t.rate_limit ~ip:inv.R.remote_ip ~account:(token_rate_key "step-up" token) with
      | Ok () -> ()
      | Error retry -> too_many retry
    in
    let mfa_doc (step_up : login_step_up) =
      Bson.doc
        [
          ("mfaRequired", Bson.Bool true);
          ("userId", Bson.str step_up.user.id);
          ("mfaToken", Bson.str (Challenge.token_to_string step_up.step_up.token));
        ]
    in
    (* the connection is theirs for as long as the session of this token lives *)
    let signed_in_doc inv ?(more = []) (u : user) token =
      let login_session = Option.map (fun (s : session) -> s.sid) (Result.to_option (verify_session t token)) in
      inv.R.set_user_id ?login_session (Some u.id);
      Bson.doc (("id", Bson.str u.id) :: ("token", Bson.str token) :: more)
    in
    let login_doc inv = function Error e -> forbidden (client_message e) | Ok (u, token) -> signed_in_doc inv u token in
    let login_completion_doc inv = function
      | Error e -> forbidden (client_message e)
      | Ok (Complete_login (u, token)) -> signed_in_doc inv u token
      | Ok (Step_up_required step_up) -> mfa_doc step_up
    in
    let current_user_method inv = function
      | [] -> (
        match ddp_session_doc t inv.R.user_id with
        | Ok doc -> doc
        | Error e -> forbidden (client_message e))
      | _ -> bad_request "currentUser expects no arguments"
    in
    let create_user_method inv = function
      | [ Bson.Document _ ] when t.config.forbid_client_account_creation ->
        forbidden "client account creation is disabled"
      | [ Bson.Document _ as d ] ->
        throttle_create_user inv;
        let username = doc_get_string d "username" in
        let email = doc_get_string d "email" in
        let password = doc_get_string d "password" in
        let profile = doc_get_doc d "profile" in
        (match password with
        | None -> bad_request "createUser expects a password"
        | Some password -> (
          match create_user t ?username ?email ~password ?profile () with
          | Error e -> forbidden (client_message e)
          | Ok u ->
            (* With require_verified_email, a brand-new user has no verified email, so [finish_login]
               would reject ("Email not verified") → a 403 that orphans the just-created row AND skips
               the verification send. Detect that case up front: send the verification email (so the
               address CAN be verified) and return a no-token "verify first" outcome — the row exists,
               but no session is minted and the invocation stays anonymous. *)
            if t.config.require_verified_email && not (List.exists (fun e -> e.verified) u.emails) then (
              tell_unless_sent (send_verification_email t u.id);
              Bson.doc
                [
                  ("id", Bson.str u.id);
                  ("user", user_doc u);
                  ("verificationRequired", Bson.Bool true);
                ])
            else (
              match finish_login t ~strategy:"createUser" u with
              | Error e -> forbidden (client_message e)
              | Ok (_, token) ->
                (* Meteor's Accounts.config({sendVerificationEmail}) — best-effort, never blocks signup *)
                if t.config.auto_send_verification_email then tell_unless_sent (send_verification_email t u.id);
                signed_in_doc inv ~more:[ ("user", user_doc u) ] u token)))
      | _ -> bad_request "createUser expects one document argument"
    in
    let login_method inv = function
      | [ selector; Bson.String password ] -> (
        match selector_of_bson selector with
        | Error reason -> bad_request reason
        | Ok selector ->
          throttle_login inv selector;
          login_completion_doc inv (login_with_password_completion t selector ~password))
      | [ Bson.Document _ as d ] -> begin
        match doc_get_string d "resume" with
        | Some token -> login_doc inv (login_with_token t (token_of_string token))
        | None -> begin
          match (doc_get_string d "strategy", Bson.get d "credentials") with
          | Some strategy, Some credentials ->
            login_completion_doc inv (login_with_strategy_completion t strategy ~credentials)
          | _ -> (
            match (Bson.get d "user", doc_get_string d "password") with
            | Some selector, Some password ->
              (match selector_of_bson selector with
              | Error reason -> bad_request reason
              | Ok selector ->
                throttle_login inv selector;
                login_completion_doc inv (login_with_password_completion t selector ~password))
            | _ -> (
              match (doc_get_string d "token", doc_get_string d "code") with
              | Some token, Some code ->
                (* passwordless sign-in: consume the OTP token+code → session. Throttled by IP + the OTP
                   token id like the OTP paw (S2). Step-up via passwordless isn't carried over DDP here
                   (errors); such users complete via the HTTP paw. *)
                ( match Throttle.login_allowed t.rate_limit ~ip:inv.R.remote_ip ~account:(token_rate_key "otp" token) with
                | Error retry -> too_many retry
                | Ok () -> (
                  match
                    login_with_email_otp t (email_service t ()) ~allow_signup:(not t.config.forbid_client_account_creation)
                      ~token:(Challenge.token_of_string token) ~code ()
                  with
                  | Error e -> forbidden (client_message e)
                  | Ok login -> signed_in_doc inv login.user login.token ) )
              | _ -> (
                match Bson.get d "oauth" with
                | Some (Bson.Document _ as o) -> (
                  match (doc_get_string o "credentialToken", doc_get_string o "credentialSecret") with
                  | Some credential_token, Some credential_secret -> (
                    (* OAuth-over-DDP popup handshake: replay the single-use credential issued by the
                       popup callback, then mint the session here (MFA step-up still applies). *)
                    match consume_oauth_credential t ~credential_token ~credential_secret with
                    | Error e -> forbidden (client_message e)
                    | Ok (user_id, provider) -> (
                      match find_required_user t user_id with
                      | Error e -> forbidden (client_message e)
                      | Ok user ->
                        let strategy = match provider with Some p -> "oauth:" ^ p | None -> "oauth" in
                        login_completion_doc inv (complete_login_unless_mfa t ~strategy user)))
                  | _ -> bad_request "login {oauth} expects {credentialToken, credentialSecret}")
                | _ ->
                  bad_request
                    "login expects {user, password}, {strategy, credentials}, {token, code}, {oauth}, or {resume}" ) ))
        end
      end
      | _ -> bad_request "login expects selector/password"
    in
    let logout_method inv = function
      | [] ->
        end_session t ~user_id:inv.R.user_id ~sid:inv.R.login_session;
        inv.R.set_user_id None;
        Bson.bool true
      | _ -> bad_request "logout expects no arguments"
    in
    let logout_other_clients_method inv = function
      | [] -> (
        match inv.R.user_id with
        | None -> forbidden "Not logged in"
        | Some uid -> (
          login_doc inv (logout_other_clients_and_refresh t ?current_sid:inv.R.login_session uid)))
      | _ -> bad_request "logoutOtherClients expects no arguments"
    in
    let change_password_method inv = function
      | [ Bson.String old_password; Bson.String new_password ] -> (
        match inv.R.user_id with
        | None -> forbidden "Not logged in"
        | Some uid -> (
          match change_password t ?current_sid:inv.R.login_session uid ~old_password ~new_password with
          | Ok () -> Bson.bool true
          | Error e -> forbidden (client_message e)))
      | _ -> bad_request "changePassword expects old and new password strings"
    in
    let reset_password_method inv = function
      | [ Bson.String token; Bson.String password ] -> (
        match reset_password_completion t (Challenge.token_of_string token) ~password with
        | Ok (Complete_login (user, token)) -> login_doc inv (Ok (user, token))
        | Ok (Step_up_required step_up) -> mfa_doc step_up
        | Error e -> forbidden (client_message e))
      | _ -> bad_request "resetPassword expects token and password strings"
    in
    let verify_email_method inv = function
      | [ Bson.String token ] -> (
        match verify_email_completion t (Challenge.token_of_string token) with
        | Ok (Complete_login (user, token)) -> login_doc inv (Ok (user, token))
        | Ok (Step_up_required step_up) -> mfa_doc step_up
        | Error e -> forbidden (client_message e))
      | _ -> bad_request "verifyEmail expects one token string"
    in
    let enroll_account_method inv = function
      | [ Bson.String token; Bson.String password ] -> (
        match enroll_account_completion t (Challenge.token_of_string token) ~password with
        | Ok (Complete_login (user, token)) -> login_doc inv (Ok (user, token))
        | Ok (Step_up_required step_up) -> mfa_doc step_up
        | Error e -> forbidden (client_message e))
      | _ -> bad_request "enrollAccount expects token and password strings"
    in
    let complete_login_step_up_method inv = function
      | [ Bson.Document _ as d ] -> (
        match doc_get_string d "mfaToken" with
        | None -> bad_request "completeLoginStepUp expects mfaToken"
        | Some mfa_token ->
          throttle_step_up inv mfa_token;
          let token = Challenge.token_of_string mfa_token in
          ( match (doc_get_string d "totpId", doc_get_string d "code", doc_get_string d "backupCode") with
          | Some totp_id, Some code, _ -> login_doc inv (complete_login_step_up_totp t token ~totp_id ~code)
          | _, _, Some code -> login_doc inv (complete_login_step_up_backup t token ~code)
          | _ -> bad_request "completeLoginStepUp expects {mfaToken, totpId, code} or {mfaToken, backupCode}" ))
      | _ -> bad_request "completeLoginStepUp expects one document argument"
    in
    let forgot_password_method inv = function
      | [ Bson.Document _ as d ] -> (
        match doc_get_string d "email" with
        | None -> bad_request "forgotPassword expects an email"
        | Some email ->
          (* always ok, whether the address has an account or not *)
          throttle_mail inv email;
          tell_unless_sent (send_reset_password_email t email);
          Bson.doc [ ("ok", Bson.Bool true) ])
      | _ -> bad_request "forgotPassword expects one document argument"
    in
    let request_login_token_method inv = function
      | [ Bson.Document _ as d ] -> (
        match doc_get_string d "email" with
        | None -> bad_request "requestLoginToken expects an email"
        | Some email ->
          (* the code goes by mail, and the token that belongs to it is the answer; anybody may sign up like this, so it says nothing *)
          throttle_mail inv email;
          ( match send_login_token_email t email with
          | Ok token -> Bson.doc [ ("token", Bson.str token) ]
          | Error e -> forbidden e ))
      | _ -> bad_request "requestLoginToken expects one document argument"
    in
    (* the config method gate: register only the methods [Wiring.method_enabled] approves for [t].
       Today that predicate is constant-true (the umbrella config carries no method allow-list yet),
       so the full Meteor-shaped method set is installed exactly as before — the seam is here for a
       later narrowing pass without touching the functor parameter [R]. *)
    R.methods
      (List.filter
         (fun (name, _) -> Wiring.method_enabled t name)
         [
           ("createUser", create_user_method);
           ("currentUser", current_user_method);
           ("login", login_method);
           ("logout", logout_method);
           ("logoutOtherClients", logout_other_clients_method);
           ("changePassword", change_password_method);
           ("resetPassword", reset_password_method);
           ("verifyEmail", verify_email_method);
           ("enrollAccount", enroll_account_method);
           ("completeLoginStepUp", complete_login_step_up_method);
           ("forgotPassword", forgot_password_method);
           ("requestLoginToken", request_login_token_method);
         ])
end


(* ---- inline tests: the DDP method handlers (driven through Test_methods) ---- *)

module Test_methods_runtime = struct
  type doc = Bson.t
  type invocation = { user_id : string option; remote_ip : string option; is_simulation : bool; login_session : string option; set_user_id : ?login_session:string -> string option -> unit }
  exception Error of { code : string; reason : string }
  let registered : (string * (invocation -> doc list -> doc)) list ref = ref []
  let methods xs = registered := xs @ !registered
end

module Test_methods = Methods (Test_methods_runtime)

let find_registered_ name =
  match List.assoc_opt name !(Test_methods_runtime.registered) with
  | Some f -> f
  | None -> failwith ("missing registered method: " ^ name)

let%test_unit "methods: a connection stands on the session that it signed in with: logout ends that one, changePassword keeps it" =
  Test_methods_runtime.registered := [];
  let a = test_accounts () in
  let u = Result.get_ok (create_user a ~username:"ada" ~password:"pw" ()) in
  Test_methods.register a;
  (* a connection: calls a method as who it is by then *)
  let connection () =
    let who = ref None and session = ref None in
    let set_user_id ?login_session u = who := u; session := login_session in
    let call name params =
      let inv = { Test_methods_runtime.user_id = !who; remote_ip = None; is_simulation = false; login_session = !session; set_user_id } in
      ignore ((find_registered_ name) inv params)
    in
    call "login" [ Bson.str "ada"; Bson.str "pw" ];
    let sid = Option.get !session in
    (call, fun () -> session_lives a ~user_id:u.id ~session_id:sid)
  in
  let one, one_lives = connection () and _, two_lives = connection () and three, three_lives = connection () in
  let are what expected = Hunt_unit.check what ([ one_lives (); two_lives (); three_lives () ] = expected) in
  are "signed in" [ true; true; true ];
  three "logout" [];
  are "one has signed out" [ true; true; false ];
  one "changePassword" [ Bson.str "pw"; Bson.str "another" ];
  are "one has a new password" [ true; false; false ]

let%test "methods: login {oauth} consumes a popup credential and mints a session" =
  Test_methods_runtime.registered := [];
  let a = test_accounts () in
  match create_user a ~username:"ada" ~password:"pw" () with
  | Error _ -> false
  | Ok u -> (
    Test_methods.register a;
    let rebound = ref None in
    let inv =
      { Test_methods_runtime.user_id = None; remote_ip = None; is_simulation = false; login_session = None; set_user_id = (fun ?login_session:_ uid -> rebound := uid) }
    in
    match issue_oauth_credential a ~user_id:u.id ~provider:"github" () with
    | Error _ -> false
    | Ok (ct, cs) -> (
      let arg = Bson.doc [ ("oauth", Bson.doc [ ("credentialToken", Bson.str ct); ("credentialSecret", Bson.str cs) ]) ] in
      match find_registered_ "login" inv [ arg ] with
      | Bson.Document kvs ->
        let id_ok =
          match (List.assoc_opt "id" kvs, !rebound) with
          | Some (Bson.String id), Some uid -> id = uid && uid = u.id
          | _ -> false
        in
        let token_ok =
          match List.assoc_opt "token" kvs with
          | Some (Bson.String tok) -> verify_token a (token_of_string tok) = Ok u.id
          | _ -> false
        in
        id_ok && token_ok
      | _ -> false))

let%test "methods: login {oauth} rejects an unknown or replayed credential" =
  Test_methods_runtime.registered := [];
  let a = test_accounts () in
  match create_user a ~username:"ada" ~password:"pw" () with
  | Error _ -> false
  | Ok u ->
    Test_methods.register a;
    let inv = { Test_methods_runtime.user_id = None; remote_ip = None; is_simulation = false; login_session = None; set_user_id = (fun ?login_session:_ _ -> ()) } in
    let rejected ct cs =
      let arg = Bson.doc [ ("oauth", Bson.doc [ ("credentialToken", Bson.str ct); ("credentialSecret", Bson.str cs) ]) ] in
      match find_registered_ "login" inv [ arg ] with
      | _ -> false
      | exception Test_methods_runtime.Error { code = "403"; _ } -> true
      | exception _ -> false
    in
    let unknown = rejected "no-such-token" "no-such-secret" in
    let replayed =
      match issue_oauth_credential a ~user_id:u.id () with
      | Ok (ct, cs) ->
        ignore (consume_oauth_credential a ~credential_token:ct ~credential_secret:cs);
        rejected ct cs
      | Error _ -> false
    in
    unknown && replayed

let%test "methods: login {oauth} still demands MFA step-up for an mfa-enabled user" =
  Test_methods_runtime.registered := [];
  let store = memory_store () in
  let a = make ~secret:"accounts-test-oauth-mfa" ~store ~password_hasher:test_hasher () in
  match create_user a ~username:"ada" ~password:"pw" () with
  | Error _ -> false
  | Ok u ->
    ignore (store.mfa.Mfa.upsert (test_active_totp u.id));
    Test_methods.register a;
    let inv = { Test_methods_runtime.user_id = None; remote_ip = None; is_simulation = false; login_session = None; set_user_id = (fun ?login_session:_ _ -> ()) } in
    ( match issue_oauth_credential a ~user_id:u.id ~provider:"github" () with
    | Error _ -> false
    | Ok (ct, cs) -> (
      let arg = Bson.doc [ ("oauth", Bson.doc [ ("credentialToken", Bson.str ct); ("credentialSecret", Bson.str cs) ]) ] in
      match find_registered_ "login" inv [ arg ] with
      | Bson.Document kvs -> List.assoc_opt "mfaRequired" kvs = Some (Bson.Bool true)
      | _ -> false ))

let%test "oauth popup callback hands the opener a credential that completes login over DDP" =
  Test_methods_runtime.registered := [];
  let a = test_accounts () in
  Test_methods.register a;
  let provider = oauth_provider_ () in
  let authorize = oauth_authorize_paw a provider ~path:"/oauth/start" ~error:"/oauth/error" () in
  let browser = browser_ () in
  let start = browser authorize "/oauth/start" "" in
  match Option.bind (location_ start) (fun url -> query_param_ url "state") with
  | None -> false
  | Some state -> (
    let key = match Identity.oauth ~provider:"github" ~subject:"ada" with Ok key -> key | Error _ -> assert false in
    let callback =
      oauth_callback_popup_paw a provider ~path:"/oauth/popup"
        ~exchange:(fun (_state : OAuth.state) ~code ->
          if code = "ok" then Ok (external_identity key ~email:"ada@example.com" ~email_verified:true)
          else Error (Login_rejected "bad_code"))
        ()
    in
    let r =
      browser callback "/oauth/popup" ("code=ok&state=" ^ H.percent_encode state)
    in
    (* the bounce page embeds [var d={...}] and posts it to the opener; pull the flat payload out *)
    let payload =
      let body = r.H.body in
      let find sub =
        let n = String.length body and m = String.length sub in
        let rec go i = if i + m > n then None else if String.sub body i m = sub then Some i else go (i + 1) in
        go 0
      in
      match find "var d=" with
      | None -> None
      | Some k -> (
        let i = k + String.length "var d=" in
        match String.index_from_opt body i '}' with
        | Some j -> Json.parse_opt (String.sub body i (j - i + 1))
        | None -> None)
    in
    match (r.H.status, payload) with
    | 200, Some (Json.Obj kvs) -> (
      let field key = match List.assoc_opt key kvs with Some (Json.String v) -> Some v | _ -> None in
      match (field "credentialToken", field "credentialSecret") with
      | Some ct, Some cs -> (
        let inv = { Test_methods_runtime.user_id = None; remote_ip = None; is_simulation = false; login_session = None; set_user_id = (fun ?login_session:_ _ -> ()) } in
        let arg = Bson.doc [ ("oauth", Bson.doc [ ("credentialToken", Bson.str ct); ("credentialSecret", Bson.str cs) ]) ] in
        match find_registered_ "login" inv [ arg ] with
        | Bson.Document login_kvs -> (
          match List.assoc_opt "token" login_kvs with
          | Some (Bson.String tok) -> Result.is_ok (verify_token a (token_of_string tok))
          | _ -> false)
        | _ -> false)
      | _ -> false)
    | _ -> false)

let%test "methods: login rebinds the invocation user_id and returns a token" =
  Test_methods_runtime.registered := [];
  let a = test_accounts () in
  let _ = create_user a ~username:"ada" ~password:"pw" () in
  Test_methods.register a;
  let rebound = ref None in
  let inv = { Test_methods_runtime.user_id = None; remote_ip = None; is_simulation = false; login_session = None; set_user_id = (fun ?login_session:_ u -> rebound := u) } in
  match find_registered_ "login" inv [ Bson.str "ada"; Bson.str "pw" ] with
  | Bson.Document kvs ->
    let id_ok = match (List.assoc_opt "id" kvs, !rebound) with Some (Bson.String a), Some b -> a = b | _ -> false in
    let token_ok =
      match List.assoc_opt "token" kvs with Some (Bson.String tok) -> Result.is_ok (verify_token a tok) | _ -> false
    in
	    id_ok && token_ok
	  | _ -> false

let%test "methods: currentUser returns the canonical safe session payload" =
  Test_methods_runtime.registered := [];
  let a = test_accounts () in
  match create_user a ~username:"ada" ~password:"pw" () with
  | Error _ -> false
  | Ok u ->
    Test_methods.register a;
    let inv =
      { Test_methods_runtime.user_id = Some u.id; remote_ip = None; is_simulation = false; login_session = None; set_user_id = (fun ?login_session:_ _ -> ()) }
    in
    (match find_registered_ "currentUser" inv [] with
    | Bson.Document _ as doc -> (
      match (Bson.get_string doc "userId", Bson.get doc "user", Bson.get doc "authContext") with
      | Some uid, Some (Bson.Document user_fields), Some Bson.Null ->
        uid = u.id && List.assoc_opt "id" user_fields = Some (Bson.String u.id)
      | _ -> false)
    | _ -> false
    | exception Test_methods_runtime.Error _ -> false)

let%test "methods: login returns MFA step-up instead of rebinding when active MFA exists" =
  Test_methods_runtime.registered := [];
  let store = memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:test_hasher () in
  match create_user a ~username:"ada" ~password:"pw" () with
  | Error _ -> false
  | Ok u ->
    ignore (store.mfa.Mfa.upsert (test_active_totp u.id));
    Test_methods.register a;
    let rebound = ref None in
    let inv = { Test_methods_runtime.user_id = None; remote_ip = None; is_simulation = false; login_session = None; set_user_id = (fun ?login_session:_ uid -> rebound := uid) } in
    (match find_registered_ "login" inv [ Bson.str "ada"; Bson.str "pw" ] with
    | Bson.Document kvs ->
      !rebound = None
      && List.assoc_opt "mfaRequired" kvs = Some (Bson.Bool true)
      && List.assoc_opt "userId" kvs = Some (Bson.String u.id)
      &&
      (match List.assoc_opt "mfaToken" kvs with
      | Some (Bson.String token) ->
        Result.is_ok
          (Mfa.consume_step_up (mfa_service a) ~expected_user:u.id (Challenge.token_of_string token))
	    | _ -> false)
    | _ -> false
    | exception Test_methods_runtime.Error _ -> false)

let%test "methods: completeLoginStepUp completes TOTP and rebinds the invocation" =
  Test_methods_runtime.registered := [];
  let store = Store.minimongo () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:test_hasher () in
  match create_user a ~username:"ada" ~password:"pw" () with
  | Error _ -> false
  | Ok user -> (
    match enroll_totp a user.id with
    | Error _ -> false
    | Ok setup -> (
      let initial_code = Mfa.totp_code ~time:1_000. setup.totp in
      match confirm_totp_enrollment a setup.enrollment.id ~time:1_000. ~code:initial_code with
      | Error _ -> false
      | Ok active ->
        Test_methods.register a;
        let rebound = ref None in
        let inv = { Test_methods_runtime.user_id = None; remote_ip = None; is_simulation = false; login_session = None; set_user_id = (fun ?login_session:_ uid -> rebound := uid) } in
        (match find_registered_ "login" inv [ Bson.str "ada"; Bson.str "pw" ] with
        | Bson.Document kvs -> (
          match List.assoc_opt "mfaToken" kvs with
          | Some (Bson.String mfa_token) -> (
            let code = Mfa.totp_code setup.totp in
            match
              find_registered_ "completeLoginStepUp" inv
                [
                  Bson.doc
                    [
                      ("mfaToken", Bson.str mfa_token);
                      ("totpId", Bson.str active.id);
                      ("code", Bson.str code);
                    ];
                ]
            with
            | Bson.Document session ->
              !rebound = Some user.id
              &&
              (match List.assoc_opt "token" session with
              | Some (Bson.String token) -> Result.is_ok (login_with_token a token)
              | _ -> false)
            | _ -> false
            | exception Test_methods_runtime.Error _ -> false)
          | _ -> false)
        | _ -> false
        | exception Test_methods_runtime.Error _ -> false)))

let%test "methods: completeLoginStepUp throttles brute-forced second-factor codes with a 429" =
  Test_methods_runtime.registered := [];
  let store = Store.minimongo () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:test_hasher () in
  match create_user a ~username:"ada" ~password:"pw" () with
  | Error _ -> false
  | Ok user -> (
    match enroll_totp a user.id with
    | Error _ -> false
    | Ok setup -> (
      let code0 = Mfa.totp_code ~time:1_000. setup.totp in
      match confirm_totp_enrollment a setup.enrollment.id ~time:1_000. ~code:code0 with
      | Error _ -> false
      | Ok active ->
        Test_methods.register a;
        let inv = { Test_methods_runtime.user_id = None; remote_ip = Some "203.0.113.20"; is_simulation = false; login_session = None; set_user_id = (fun ?login_session:_ _ -> ()) } in
        (match find_registered_ "login" inv [ Bson.str "ada"; Bson.str "pw" ] with
        | Bson.Document kvs -> (
          match List.assoc_opt "mfaToken" kvs with
          | Some (Bson.String mfa_token) ->
            (* hammer a FIXED mfaToken with a wrong code; the throttle must cut in with a 429 before the
               6-digit space can be exhausted within the token's TTL — and must not block the first try *)
            let attempt () =
              try
                ignore
                  (find_registered_ "completeLoginStepUp" inv
                     [ Bson.doc [ ("mfaToken", Bson.str mfa_token); ("totpId", Bson.str active.id); ("code", Bson.str "000000") ] ]);
                "ok"
              with Test_methods_runtime.Error { code; _ } -> code
            in
            let codes = List.map (fun _ -> attempt ()) [ 1; 2; 3; 4; 5 ] in
            (match codes with first :: _ -> first <> "429" | [] -> false) && List.mem "429" codes
          | _ -> false)
        | _ -> false
        | exception Test_methods_runtime.Error _ -> false)))

let%test_unit "methods: signing in anew gives no new tries at a second factor" =
  Test_methods_runtime.registered := [];
  let a, account, later = with_authenticators_ () in
  let _, factor, code, _ = account "ada" in
  Test_methods.register a;
  let inv = { Test_methods_runtime.user_id = None; remote_ip = None; is_simulation = false; login_session = None; set_user_id = (fun ?login_session:_ _ -> ()) } in
  let call name args = match find_registered_ name inv args with Bson.Document fields -> Ok fields | _ -> Ok [] | exception Test_methods_runtime.Error { reason; _ } -> Error reason in
  let sign_in () = List.assoc "mfaToken" (Result.get_ok (call "login" [ Bson.str "ada"; Bson.str "pw" ])) in
  let try_ token code = Result.map ignore (call "completeLoginStepUp" [ Bson.doc [ ("mfaToken", token); ("totpId", Bson.str factor); ("code", Bson.str code) ] ]) in
  let wrong = no_code_ [ code (); code ~steps:1 () ] in
  List.iter (fun _ -> Hunt_unit.check_eq "a wrong one" ~expected:(Error "Incorrect MFA code") ~got:(try_ (sign_in ()) wrong)) [ 1; 2; 3; 4; 5 ];
  Hunt_unit.check_eq "the sixth, though it is right" ~expected:(Error "Too many codes were wrong, try again in 3 minutes") ~got:(try_ (sign_in ()) (code ()));
  later 180.;
  Hunt_unit.check_eq "three minutes later" ~expected:(Ok ()) ~got:(try_ (sign_in ()) (code ()))

let%test "methods: createUser rebinds the invocation user_id and returns a resumable token" =
  Test_methods_runtime.registered := [];
  let a = test_accounts () in
  Test_methods.register a;
  let rebound = ref None in
  let inv = { Test_methods_runtime.user_id = None; remote_ip = None; is_simulation = false; login_session = None; set_user_id = (fun ?login_session:_ u -> rebound := u) } in
  match
    find_registered_ "createUser" inv
      [ Bson.doc [ ("username", Bson.str "ada"); ("password", Bson.str "pw") ] ]
  with
  | Bson.Document kvs ->
    let id_ok = match (List.assoc_opt "id" kvs, !rebound) with Some (Bson.String a), Some b -> a = b | _ -> false in
    let token_ok =
      match List.assoc_opt "token" kvs with Some (Bson.String tok) -> Result.is_ok (login_with_token a tok) | _ -> false
    in
    let user_ok = match List.assoc_opt "user" kvs with Some (Bson.Document _) -> true | _ -> false in
    id_ok && token_ok && user_ok
  | _ -> false

let%test "methods: createUser requires a password" =
  Test_methods_runtime.registered := [];
  let a = test_accounts () in
  Test_methods.register a;
  let inv =
    { Test_methods_runtime.user_id = None; remote_ip = None; is_simulation = false; login_session = None; set_user_id = (fun ?login_session:_ _ -> ()) }
  in
  match find_registered_ "createUser" inv [ Bson.doc [ ("username", Bson.str "ada") ] ] with
  | _ -> false
  | exception Test_methods_runtime.Error { code = "400"; reason = "createUser expects a password" } -> true
  | exception Test_methods_runtime.Error _ -> false

let%test "methods: createUser is rejected (403) when config.forbid_client_account_creation is set" =
  Test_methods_runtime.registered := [];
  let a = test_accounts () in
  configure a { default_config with forbid_client_account_creation = true };
  Test_methods.register a;
  let inv =
    { Test_methods_runtime.user_id = None; remote_ip = None; is_simulation = false; login_session = None; set_user_id = (fun ?login_session:_ _ -> ()) }
  in
  (* the client signup method is refused; server-side [create_user] is unaffected *)
  match find_registered_ "createUser" inv [ Bson.doc [ ("username", Bson.str "ada"); ("password", Bson.str "pw") ] ] with
  | _ -> false
  | exception Test_methods_runtime.Error { code = "403"; _ } -> Result.is_ok (create_user a ~username:"ada" ~password:"pw" ())
  | exception Test_methods_runtime.Error _ -> false

(* A Store_error carries raw driver text (Printexc.to_string of a Mongo/Burrow exception). That detail
   must NOT cross to a DDP client — it is mapped to a fixed generic message at the method boundary while
   the detail is logged server-side. This forces a store error with a recognizable secret payload and
   asserts the client sees "internal error", never the payload. Red pre-fix (raw text forwarded). *)
let%test "methods: a Store_error is redacted to a generic message at the DDP boundary" =
  Test_methods_runtime.registered := [];
  let secret = "RAW-DRIVER-SECRET-LEAK-mongodb://user:pw@host" in
  let a = make ~secret:"accounts-test-redact" ~store:(Store.unavailable secret) ~password_hasher:test_hasher () in
  Test_methods.register a;
  let inv = { Test_methods_runtime.user_id = None; remote_ip = None; is_simulation = false; login_session = None; set_user_id = (fun ?login_session:_ _ -> ()) } in
  (* createUser hits the (unavailable) store, which returns Store_error secret *)
  match find_registered_ "createUser" inv [ Bson.doc [ ("username", Bson.str "ada"); ("password", Bson.str "pw") ] ] with
  | _ -> false
  | exception Test_methods_runtime.Error { code = "403"; reason } ->
    reason = "internal error"
    && not
         (let n = String.length secret and m = String.length reason in
          let rec contains i = i + n <= m && (String.sub reason i n = secret || contains (i + 1)) in
          contains 0)
  | exception Test_methods_runtime.Error _ -> false

(* With require_verified_email, a brand-new user has no verified email, so [finish_login] cannot issue a
   session. The pre-fix createUser still tried it and turned the 403 into the client error — AND the
   verification email (queued AFTER the success branch) never fired: an unverifiable, unloginnable
   orphan with no email out. createUser must instead create the row, SEND the verification email, and
   return a no-token "verify first" outcome. This guard captures the mailer + asserts all three: the
   row exists, exactly one verification mail went out, and the result is {id, user, verificationRequired}
   with NO token and NO 403. It FAILS on the pre-fix method (403 raised, zero mail). *)
let%test "methods: createUser under require_verified_email sends verification + returns a no-token outcome" =
  Test_methods_runtime.registered := [];
  let tr, sent = Fennec_mail.capture () in
  Fennec_mail.set_transport tr;
  let a = make ~secret:"accounts-test-secret-cuve" ~store:(memory_store ()) ~password_hasher:test_hasher () in
  configure a { default_config with require_verified_email = true };
  set_email_templates a (Mailer.default ~site_name:"Acme" ~from:(Fennec_mail.Address.v "no-reply@acme.test") ());
  Test_methods.register a;
  let rebound = ref None in
  let inv = { Test_methods_runtime.user_id = None; remote_ip = None; is_simulation = false; login_session = None; set_user_id = (fun ?login_session:_ u -> rebound := u) } in
  match
    find_registered_ "createUser" inv
      [ Bson.doc [ ("username", Bson.str "ada"); ("email", Bson.str "ada@example.com"); ("password", Bson.str "pw") ] ]
  with
  | Bson.Document kvs ->
    (* the row exists (server-side); the client did NOT get a session token, but DID get a clear signal *)
    let user_exists = match find_by_selector a (By_email "ada@example.com") with Ok (Some _) -> true | _ -> false in
    let no_token = List.assoc_opt "token" kvs = None in
    let verify_flag = List.assoc_opt "verificationRequired" kvs = Some (Bson.Bool true) in
    let has_id = match List.assoc_opt "id" kvs with Some (Bson.String _) -> true | _ -> false in
    (* not logged in: the invocation user_id is NOT rebound to a live session *)
    let not_session_bound = !rebound = None in
    (* exactly one verification email was delivered to the address *)
    let mailed =
      match sent () with
      | [ m ] -> List.exists (fun (ad : Fennec_mail.Address.t) -> ad.email = "ada@example.com") m.Fennec_mail.to_
      | _ -> false
    in
    user_exists && no_token && verify_flag && has_id && not_session_bound && mailed
  | _ -> false
  | exception Test_methods_runtime.Error _ -> false

(* a brute-force throttle wired with a frozen clock: the default 5/10 s limit refills 0 tokens, so
   exactly five attempts pass before the bucket is empty *)
let throttled_accounts () =
  make ~secret:"accounts-test-secret" ~store:(memory_store ()) ~password_hasher:test_hasher
    ~rate_limit:(Throttle.make ~now:(fun () -> 0.) ()) ()

let%test "methods: login throttles the sixth rapid attempt with a 429 (brute-force defense)" =
  Test_methods_runtime.registered := [];
  let a = throttled_accounts () in
  let _ = create_user a ~username:"ada" ~password:"pw" () in
  Test_methods.register a;
  let inv =
    { Test_methods_runtime.user_id = None; remote_ip = Some "203.0.113.7"; is_simulation = false; login_session = None; set_user_id = (fun ?login_session:_ _ -> ()) }
  in
  (* each wrong-password try is a normal 403 (Invalid_password) AND spends a token; the sixth is
     refused up front with 429 before the password is ever checked *)
  let code () =
    try ignore (find_registered_ "login" inv [ Bson.str "ada"; Bson.str "wrong" ]); "ok"
    with Test_methods_runtime.Error { code; _ } -> code
  in
  List.for_all (fun _ -> code () = "403") [ 1; 2; 3; 4; 5 ] && code () = "429"

let%test "methods: createUser throttles repeated signups from one IP with a 429" =
  Test_methods_runtime.registered := [];
  let a = throttled_accounts () in
  Test_methods.register a;
  let inv =
    { Test_methods_runtime.user_id = None; remote_ip = Some "203.0.113.9"; is_simulation = false; login_session = None; set_user_id = (fun ?login_session:_ _ -> ()) }
  in
  let signup n =
    try
      ignore
        (find_registered_ "createUser" inv
           [ Bson.doc [ ("username", Bson.str (Printf.sprintf "u%d" n)); ("password", Bson.str "pw") ] ]);
      "ok"
    with Test_methods_runtime.Error { code; _ } -> code
  in
  List.for_all (fun n -> signup n = "ok") [ 1; 2; 3; 4; 5 ] && signup 6 = "429"

let%test "methods: login throttle is keyed by IP and account, not global" =
  Test_methods_runtime.registered := [];
  let a = throttled_accounts () in
  let _ = create_user a ~username:"ada" ~password:"pw" () in
  let _ = create_user a ~username:"bob" ~password:"pw" () in
  Test_methods.register a;
  let code ip selector pw =
    let inv = { Test_methods_runtime.user_id = None; remote_ip = Some ip; is_simulation = false; login_session = None; set_user_id = (fun ?login_session:_ _ -> ()) } in
    try ignore (find_registered_ "login" inv [ Bson.str selector; Bson.str pw ]); "ok"
    with Test_methods_runtime.Error { code; _ } -> code
  in
  (* exhaust ada's budget from one address *)
  List.iter (fun _ -> ignore (code "198.51.100.1" "ada" "wrong")) [ 1; 2; 3; 4; 5 ];
  (* ada from that address is now blocked, but bob from another address logs in unimpeded *)
  code "198.51.100.1" "ada" "pw" = "429" && code "198.51.100.2" "bob" "pw" = "ok"

let%test "methods: login can resume an explicit token and return a replacement" =
  Test_methods_runtime.registered := [];
  let a = test_accounts () in
  let token =
    match create_user a ~username:"ada" ~password:"pw" () with
    | Error _ -> ""
    | Ok _ -> (
      match login_with_password a (By_username "ada") ~password:"pw" with Ok (_, token) -> token | Error _ -> "")
  in
  Test_methods.register a;
  let rebound = ref None in
  let inv = { Test_methods_runtime.user_id = None; remote_ip = None; is_simulation = false; login_session = None; set_user_id = (fun ?login_session:_ u -> rebound := u) } in
  match find_registered_ "login" inv [ Bson.doc [ ("resume", Bson.str token) ] ] with
  | Bson.Document kvs ->
    let id_ok = match (List.assoc_opt "id" kvs, !rebound) with Some (Bson.String a), Some b -> a = b | _ -> false in
    let token_ok =
      match List.assoc_opt "token" kvs with Some (Bson.String tok) -> Result.is_ok (login_with_token a tok) | _ -> false
    in
    id_ok && token_ok
  | _ -> false

let%test "methods: malformed login selectors are bad requests" =
  Test_methods_runtime.registered := [];
  let a = test_accounts () in
  Test_methods.register a;
  let inv =
    { Test_methods_runtime.user_id = None; remote_ip = None; is_simulation = false; login_session = None; set_user_id = (fun ?login_session:_ _ -> ()) }
  in
  match find_registered_ "login" inv [ Bson.doc []; Bson.str "pw" ] with
  | _ -> false
  | exception Test_methods_runtime.Error { code = "400"; reason = "login selector expects id, email, or username" } -> true
  | exception Test_methods_runtime.Error _ -> false

let%test "methods: changePassword requires login and changes the password" =
  Test_methods_runtime.registered := [];
  let a = test_accounts () in
  match create_user a ~username:"ada" ~password:"old" () with
  | Error _ -> false
  | Ok u ->
    Test_methods.register a;
    let inv =
      { Test_methods_runtime.user_id = Some u.id; remote_ip = None; is_simulation = false; login_session = None; set_user_id = (fun ?login_session:_ _ -> ()) }
    in
    (match find_registered_ "changePassword" inv [ Bson.str "old"; Bson.str "new" ] with
    | Bson.Bool true -> true
    | _ -> false)
    && login_with_password a (By_username "ada") ~password:"old" = Error Invalid_password
    && Result.is_ok (login_with_password a (By_username "ada") ~password:"new")

let%test "methods: resetPassword consumes a reset token and rebinds user_id" =
  Test_methods_runtime.registered := [];
  let a = test_accounts () in
  match create_user a ~username:"ada" ~email:"ada@example.com" ~password:"old" () with
  | Error _ -> false
  | Ok u -> (
    match issue_password_reset a "ada@example.com" with
    | Error _ | Ok None -> false
    | Ok (Some reset) ->
      Test_methods.register a;
      let rebound = ref None in
      let inv =
        { Test_methods_runtime.user_id = None; remote_ip = None; is_simulation = false; login_session = None; set_user_id = (fun ?login_session:_ uid -> rebound := uid) }
      in
      (match
         find_registered_ "resetPassword" inv
           [ Bson.str (Challenge.token_to_string reset.token); Bson.str "new" ]
       with
      | Bson.Document kvs ->
        (match (List.assoc_opt "id" kvs, !rebound) with Some (Bson.String id), Some uid -> id = uid && uid = u.id | _ -> false)
      | _ -> false)
      && login_with_password a (By_username "ada") ~password:"old" = Error Invalid_password
      && Result.is_ok (login_with_password a (By_username "ada") ~password:"new"))

let%test "methods: verifyEmail marks verified email and rebinds user_id" =
  Test_methods_runtime.registered := [];
  let store = memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:test_hasher () in
  match create_user a ~username:"ada" ~email:"ada@example.com" ~password:"pw" () with
  | Error _ -> false
  | Ok u -> (
    match issue_email_verification a u.id "ada@example.com" with
    | Error _ -> false
    | Ok issued ->
      Test_methods.register a;
      let rebound = ref None in
      let inv =
        { Test_methods_runtime.user_id = None; remote_ip = None; is_simulation = false; login_session = None; set_user_id = (fun ?login_session:_ uid -> rebound := uid) }
      in
      match find_registered_ "verifyEmail" inv [ Bson.str (Challenge.token_to_string issued.token) ] with
      | Bson.Document kvs ->
        let id_ok = match (List.assoc_opt "id" kvs, !rebound) with Some (Bson.String id), Some uid -> id = uid && uid = u.id | _ -> false in
        let user_ok =
          match store.users.find_user_by_id u.id with
          | Ok (Some user) -> List.exists (fun e -> e.address = "ada@example.com" && e.verified) user.emails
          | _ -> false
        in
        id_ok && user_ok
      | _ -> false)

let%test "methods: logoutOtherClients returns a replacement token for the current connection" =
  Test_methods_runtime.registered := [];
  let store = memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:test_hasher ~validate_every_request:true () in
  match create_user a ~username:"ada" ~password:"pw" () with
  | Error _ -> false
  | Ok u -> (
    match login_with_password a (By_username "ada") ~password:"pw" with
    | Error _ -> false
    | Ok (_, old_token) ->
      Test_methods.register a;
      let rebound = ref None in
      let inv =
        { Test_methods_runtime.user_id = Some u.id; remote_ip = None; is_simulation = false; login_session = None; set_user_id = (fun ?login_session:_ uid -> rebound := uid) }
      in
      match find_registered_ "logoutOtherClients" inv [] with
      | Bson.Document kvs ->
        let id_ok = match (List.assoc_opt "id" kvs, !rebound) with Some (Bson.String id), Some uid -> id = uid && uid = u.id | _ -> false in
        let token_ok =
          match List.assoc_opt "token" kvs with
          | Some (Bson.String tok) ->
            verify_token a old_token = Error Invalid_token && verify_token a (token_of_string tok) = Ok u.id
          | _ -> false
        in
        id_ok && token_ok
      | _ -> false)

let%test "methods: enrollAccount sets the first password and rebinds user_id" =
  Test_methods_runtime.registered := [];
  let a = test_accounts () in
  match create_user a ~username:"ada" ~email:"ada@example.com" () with
  | Error _ -> false
  | Ok u -> (
    match issue_enrollment a u.id with
    | Error _ -> false
    | Ok enrollment ->
      Test_methods.register a;
      let rebound = ref None in
      let inv =
        { Test_methods_runtime.user_id = None; remote_ip = None; is_simulation = false; login_session = None; set_user_id = (fun ?login_session:_ uid -> rebound := uid) }
      in
      match
        find_registered_ "enrollAccount" inv
          [ Bson.str (Challenge.token_to_string enrollment.token); Bson.str "pw" ]
      with
      | Bson.Document kvs ->
        let id_ok = match (List.assoc_opt "id" kvs, !rebound) with Some (Bson.String id), Some uid -> id = uid && uid = u.id | _ -> false in
        id_ok && Result.is_ok (login_with_password a (By_username "ada") ~password:"pw")
      | _ -> false)

(* an app in which only ada@example.com has an account: [ok email] is whether somebody who has forgotten the password of it is told that
   all is well *)
let%fixture forgetful_ () =
  Test_methods_runtime.registered := [];
  let a = make ~secret:"accounts-test-secret-fp" ~store:(memory_store ()) ~password_hasher:test_hasher () in
  set_email_templates a (Mailer.default ~site_name:"Acme" ~from:(Fennec_mail.Address.v "no-reply@acme.test") ());
  let _ = create_user a ~username:"ada" ~email:"ada@example.com" ~password:"pw" () in
  Test_methods.register a;
  let inv = { Test_methods_runtime.user_id = None; remote_ip = Some "203.0.113.30"; is_simulation = false; login_session = None; set_user_id = (fun ?login_session:_ _ -> ()) } in
  fun email ->
    match find_registered_ "forgotPassword" inv [ Bson.doc [ ("email", Bson.str email) ] ] with
    | Bson.Document kvs -> List.assoc_opt "ok" kvs = Some (Bson.Bool true)
    | _ -> false

let%test_unit "methods: forgotPassword does not wait for the mail server, and takes as long for everybody [budget 500ms: three waits of 50 ms]" =
  Eio_main.run @@ fun _ ->
  let ok = forgetful_ () and kept = ref 0 in
  Fennec_mail.set_transport (fun _ -> failwith "it has been called");
  Fennec_mail.set_deferred_send (fun ~later _ -> if later then incr kept; later);
  Fun.protect ~finally:(fun () -> Fennec_mail.set_deferred_send (fun ~later:_ _ -> false)) @@ fun () ->
  let asks email =
    let began = Unix.gettimeofday () in
    Hunt_unit.check (email ^ " is told that all is well") (ok email);
    Hunt_unit.check (email ^ " waits") (Unix.gettimeofday () -. began >= 0.045)
  in
  List.iter asks [ "ada@example.com"; "nobody@example.com"; "nobody" ];
  Hunt_unit.check "the mail for ada is kept for later" (!kept = 1)

let%test "methods: forgotPassword sends a reset email and is non-enumerating (always ok)" =
  let tr, sent = Fennec_mail.capture () in
  Fennec_mail.set_transport tr;
  let ok = forgetful_ () in
  (* a known and an unknown address BOTH return ok (no enumeration); only the known one delivers mail *)
  ok "ada@example.com"
  && ok "nobody@example.com"
  && (match sent () with
     | [ m ] -> List.exists (fun (ad : Fennec_mail.Address.t) -> ad.email = "ada@example.com") m.Fennec_mail.to_
     | _ -> false)

let first_code_ s =
  let n = String.length s and is_digit c = c >= '0' && c <= '9' in
  let rec go i = if i + 6 > n then None else if String.for_all is_digit (String.sub s i 6) then Some (String.sub s i 6) else go (i + 1) in
  go 0

let%test "methods: requestLoginToken emails a code; passwordless login over DDP completes the round-trip" =
  Test_methods_runtime.registered := [];
  let tr, sent = Fennec_mail.capture () in
  Fennec_mail.set_transport tr;
  let a = make ~secret:"accounts-test-secret-pwl" ~store:(Store.minimongo ()) ~password_hasher:test_hasher () in
  set_email_templates a (Mailer.default ~site_name:"Acme" ~from:(Fennec_mail.Address.v "no-reply@acme.test") ());
  Test_methods.register a;
  let inv = { Test_methods_runtime.user_id = None; remote_ip = Some "203.0.113.40"; is_simulation = false; login_session = None; set_user_id = (fun ?login_session:_ _ -> ()) } in
  ( match find_registered_ "requestLoginToken" inv [ Bson.doc [ ("email", Bson.str "ada@example.com") ] ] with
  | Bson.Document kvs -> (
    match (List.assoc_opt "token" kvs, sent ()) with
    | Some (Bson.String token), [ m ] -> (
      match first_code_ (Option.value m.Fennec_mail.text ~default:"") with
      | None -> false
      | Some code -> (
        match find_registered_ "login" inv [ Bson.doc [ ("token", Bson.str token); ("code", Bson.str code) ] ] with
        | Bson.Document session -> (
          match List.assoc_opt "token" session with
          | Some (Bson.String t2) -> Result.is_ok (login_with_token a t2)
          | _ -> false)
        | _ -> false
        | exception Test_methods_runtime.Error _ -> false))
    | _ -> false)
  | _ -> false
  | exception Test_methods_runtime.Error _ -> false )

(* a visitor who asks for a code by mail, reads the newest one, and signs in with it *)
let%fixture by_code_ a =
  Test_methods_runtime.registered := [];
  let transport, sent = Fennec_mail.capture () in
  Fennec_mail.set_transport transport;
  Test_methods.register a;
  let inv = { Test_methods_runtime.user_id = None; remote_ip = None; is_simulation = false; login_session = None; set_user_id = (fun ?login_session:_ _ -> ()) } in
  let ask address =
    match find_registered_ "requestLoginToken" inv [ Bson.doc [ ("email", Bson.str address) ] ] with
    | Bson.Document [ ("token", Bson.String token) ] -> token
    | _ -> failwith "no token"
  in
  let mailed () = Option.get (first_code_ (Option.get (List.hd (List.rev (sent ()))).Fennec_mail.text)) in
  let sign_in token code =
    match find_registered_ "login" inv [ Bson.doc [ ("token", Bson.str token); ("code", Bson.str code) ] ] with
    | Bson.Document _ -> true
    | _ | (exception Test_methods_runtime.Error _) -> false
  in
  (ask, mailed, sign_in)

let%test_unit "methods: whoever asks for a code is told a token, and that opens nothing without the code" =
  let a = wired_with_mail_ () in
  ignore (Result.get_ok (create_user a ~username:"ada" ~email:"ada@example.com" ~password:"pw" ()));
  let ask, mailed, sign_in = by_code_ a in
  let by_link token = Paw.run (Wiring.routes a) (H.make_request ~meth:H.GET ~path:"/auth/email/login-link" ~query_string:("token=" ^ H.percent_encode token) ()) in
  Hunt_unit.check "not as if it was that of a link" (not (Paw.Headers.mem (by_link (ask "ada@example.com")).H.headers "set-cookie"));
  let token = ask "ada@example.com" in
  let code = mailed () in
  let wrong = if code = "000000" then "111111" else "000000" in
  Hunt_unit.check "with a typo first" ((not (sign_in token wrong)) && sign_in token code);
  let token = ask "ada@example.com" in
  let code = mailed () in
  Hunt_unit.check "not after five wrong ones" (not (List.exists (sign_in token) [ wrong; wrong; wrong; wrong; wrong; code ]))

let%test_unit "methods: a mailed code makes an account only where visitors may make one" =
  let a = wired_with_mail_ () in
  let ask, mailed, sign_in = by_code_ a in
  let new_one () = let token = ask "new@example.com" in sign_in token (mailed ()) in
  let there_is_one () = a.store.users.find_user_by_email "new@example.com" <> Ok None in
  configure a { a.config with forbid_client_account_creation = true };
  Hunt_unit.check "not here" (not (new_one () || there_is_one ()));
  configure a { a.config with forbid_client_account_creation = false };
  Hunt_unit.check "here" (new_one () && there_is_one ())

let%test_unit "plain forms: a mailed code or a mailed link signs in, on the page that the form names, and nobody is sent mail without end" =
  let transport, sent = Fennec_mail.capture () in
  Fennec_mail.set_transport transport;
  let a = wired_with_mail_ () in
  let app = Wiring.routes a in
  let post ?(cookie = "") path fields =
    let body = String.concat "&" (List.map (fun (k, v) -> k ^ "=" ^ H.percent_encode v) fields) in
    let headers = [ ("content-type", "application/x-www-form-urlencoded"); ("cookie", cookie) ] in
    Paw.run app (H.make_request ~meth:H.POST ~path:("/auth/email/" ^ path) ~headers ~body ())
  in
  let given name (r : H.response) =
    let is_it (k, v) = String.lowercase_ascii k = "set-cookie" && String.starts_with ~prefix:(name ^ "=") v in
    Option.map (fun (_, v) -> List.hd (String.split_on_char ';' v)) (List.find_opt is_it r.headers)
  in
  let goes_to page (r : H.response) = Paw.Headers.get r.headers "location" = Some page in
  let newest () = Option.get (List.hd (List.rev (sent ()))).Fennec_mail.text in
  let ask ?(next = "/login/code") () = post "otp-request" [ ("email", "ada@example.com"); ("next", next) ] in
  let asked = ask () in
  let cookie = Option.get (given (a.cookie ^ "_code") asked) and code = Option.get (first_code_ (newest ())) in
  Hunt_unit.check "to the page for the code" (goes_to "/login/code" asked);
  Hunt_unit.check "the code alone is nothing" (given a.cookie (post "otp" [ ("code", code) ]) = None);
  let signed_in = post ~cookie "otp" [ ("code", " " ^ code ^ " "); ("next", "/inbox") ] in
  Hunt_unit.check "it signs in" (given a.cookie signed_in <> None && goes_to "/inbox" signed_in);
  Hunt_unit.check "never to another site" (goes_to "/" (ask ~next:"//evil.example" ()));
  ignore (post "login-link-request" [ ("email", "Ada@example.com") ]);
  let link = List.find (fun line -> String.contains line '?') (String.split_on_char '\n' (newest ())) in
  let path, query_string = match String.split_on_char '?' link with [ url; query ] -> (url, query) | _ -> failwith link in
  Hunt_unit.check "the link is to this site" (String.ends_with ~suffix:"/auth/email/login-link" path);
  let by_link () = Paw.run app (H.make_request ~meth:H.GET ~path:"/auth/email/login-link" ~query_string ()) in
  Hunt_unit.check "so does the link, once" (given a.cookie (by_link ()) <> None && given a.cookie (by_link ()) = None);
  Hunt_unit.check "three mails for one address, and the fourth looks the same" (goes_to "/login/code" (ask ()) && List.length (sent ()) = 3)

let%test "methods: logout clears the invocation user_id" =
  Test_methods_runtime.registered := [];
  let a = test_accounts () in
  Test_methods.register a;
  let rebound = ref (Some "ada") in
  let inv = { Test_methods_runtime.user_id = Some "ada"; remote_ip = None; is_simulation = false; login_session = None; set_user_id = (fun ?login_session:_ u -> rebound := u) } in
  match find_registered_ "logout" inv [] with Bson.Bool true -> !rebound = None | _ -> false
