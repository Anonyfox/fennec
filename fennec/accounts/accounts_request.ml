(* accounts_request.ml — the per-request paw middleware + route guards: reading the current
   user_id / auth_context / assurance / org_context off the Conn, the [paw] that verifies the
   signed login cookie, and the require_user / require_role / require_permission /
   require_assurance / require_org guards plus the scope/can/can_in authorization queries.
   Carved verbatim from accounts_base.ml. *)

open Accounts_types
open Accounts_secrets
module%fixture F = Accounts_fixtures

(* ---- request-local identity / auth-context / assurance / org-context ---- *)
let user_id c = match Conn.get c user_id_key with Some u -> u | None -> None

(* an endpoint where nobody is signed in (a public site beside an authenticated one, sharing a cookie
   domain): the request is anonymous by decree — no cookie is read, and the live socket opened from it
   is anonymous too ({!anonymous_here}) *)
let anonymous_key : bool Assigns.key = Assigns.key "fennec.accounts.anonymous"
let anonymous : Paw.t = fun c -> Conn.assign (Conn.assign (Conn.assign c user_id_key None) session_key None) anonymous_key true
let anonymous_here c = Conn.get c anonymous_key = Some true

let auth_context_of_session s =
  {
    user_id = s.uid;
    session_id = s.sid;
    strategy = s.strategy;
    factors = s.factors;
    issued_at = s.iat;
    expires_at = s.exp;
    auth_epoch = s.auth_epoch;
  }

let auth_context c =
  match Conn.get c session_key with
  | Some (Some s) -> Some (auth_context_of_session s)
  | Some None | None -> None

let assurance_of_auth_context (ctx : auth_context) =
  let factors =
    match factor_of_strategy ctx.strategy with
    | None -> ctx.factors
    | Some factor -> add_mfa_factor ctx.factors factor
  in
  match factors with
  | [] -> None
  | _ -> Some (Mfa.assurance ~now:(fun () -> ctx.issued_at) factors)

let set_assurance c assurance = Conn.assign c assurance_key (Some assurance)

let assurance c =
  match Conn.get c assurance_key with
  | Some (Some assurance) -> Some assurance
  | Some None -> None
  | None -> Option.bind (auth_context c) assurance_of_auth_context

(* a guard's refusal: the status alone — no body, no content type — so the app's [Paw.Status_pages]
   writes the page (with its own type), or the server says "<code> <reason>" *)
let refuse status c = Conn.respond c { Paw.Http.status; headers = []; body = "" }

let require_assurance ?redirect requirement () : Paw.t =
 fun c ->
  match assurance c with
  | Some current when Result.is_ok (Mfa.require requirement current) -> c
  | _ -> (
    match redirect with
    | Some location -> Conn.text ~status:302 (Conn.set_header c "location" location) ""
    | None -> refuse 403 c)

let%test "set_assurance lets verified step-up satisfy a route guard" =
  let c = Conn.make (F.get "/settings") in
  let assurance = Mfa.assurance ~now:(fun () -> 1_000.) [ Mfa.Password; Mfa.Totp ] in
  match Mfa.requirement Mfa.Multi_factor with
  | Error _ -> false
  | Ok requirement ->
    let c = set_assurance c assurance in
    let c = require_assurance requirement () c in
    Conn.resp c = None

let org_context c = match Conn.get c org_context_key with Some ctx -> ctx | None -> None

let set_org_context c ?membership org = Conn.assign c org_context_key (Some { org; membership })

let reject_org c redirect =
  match redirect with
  | Some location -> Conn.text ~status:302 (Conn.set_header c "location" location) ""
  | None -> refuse 403 c

let require_org t ?redirect ?permission () : Paw.t =
 fun c ->
  match org_context c with
  | None -> reject_org c redirect
  | Some { org; membership = None } ->
    if Org.is_active_org org && permission = None then c else reject_org c redirect
  | Some { org; membership = Some membership } -> (
    match Org.require_membership org membership with
    | Error _ -> reject_org c redirect
    | Ok () -> (
      match permission with
      | None -> c
      (* the org permission is decided by the SAME code-declared policy — the membership's role must
         grant it. No separate hardcoded org RBAC. *)
      | Some permission -> (
        match (Roles.Role.v membership.Org.role, Roles.Permission.v permission) with
        | Ok r, Ok p when Roles.role_allows t.policy ~role:r ~permission:p -> c
        | _ -> reject_org c redirect)))

let%test "require_org checks active membership and permissions" =
  let org =
    match Org.org ~id:"acme" ~name:"Acme" () with Ok org -> org | Error _ -> failwith "org"
  in
  let admin =
    match Org.membership ~org_id:"acme" ~user_id:"u1" ~role:"admin" () with
    | Ok membership -> membership
    | Error _ -> failwith "membership"
  in
  let member =
    match Org.membership ~org_id:"acme" ~user_id:"u2" ~role:"member" () with
    | Ok membership -> membership
    | Error _ -> failwith "membership"
  in
  (* org permissions resolve against the app's ONE code-declared policy: admin grants write, member does not *)
  let policy =
    Roles.policy
      [ Roles.role (Roles.Role.v_exn "admin") [ Roles.Permission.v_exn "write" ];
        Roles.role (Roles.Role.v_exn "member") [ Roles.Permission.v_exn "read" ] ]
  in
  let a = Accounts_runtime.make ~secret:"accounts-test-secret" ~store:(Accounts_store.memory_store ()) ~password_hasher:F.hasher ~policy () in
  let allowed = require_org a ~permission:"write" () (set_org_context (Conn.make (F.get "/admin")) ~membership:admin org) in
  let blocked = require_org a ~permission:"write" () (set_org_context (Conn.make (F.get "/admin")) ~membership:member org) in
  Conn.resp allowed = None && match Conn.resp blocked with Some r -> r.H.status = 403 | None -> false

let org c = Option.map (fun ctx -> ctx.org) (org_context c)
let membership c = Option.bind (org_context c) (fun ctx -> ctx.membership)

let require_org_strategy org strategy =
  match Org.decide_strategy org strategy with
  | Org.Allowed -> Ok ()
  | Org.Denied reason -> Error (Login_rejected reason)
  | Org.Requires_sso ids -> Error (Login_rejected ("SSO required: " ^ String.concat ", " ids))

let%test "require_org_strategy maps tenant SSO policy into Accounts errors" =
  let policy =
    {
      Org.sso = Org.Sso_required { connection_ids = [ "corp" ]; allow_password_fallback = false; allow_jit = true };
      mfa = Org.Mfa_optional;
      allow_public_signup = false;
    }
  in
  let org =
    match Org.org ~id:"acme" ~name:"Acme" ~policy () with Ok org -> org | Error _ -> failwith "org"
  in
  require_org_strategy org (Org.Saml "corp") = Ok ()
  && match require_org_strategy org Org.Password with Error (Login_rejected _) -> true | _ -> false

let current_user t c =
  match user_id c with None -> Ok None | Some uid -> t.store.users.find_user_by_id uid

(* ---- the cookie-verifying paw + checked_session + require_user ---- *)

(* a response that states its own caching (a fingerprinted asset, an explicit no-store) keeps it *)
let private_unless_set (r : Paw.Http.response) =
  if Paw.Headers.mem r.headers "cache-control" then r else { r with headers = ("cache-control", "private") :: r.headers }

let%test "a signed-in response is private to its reader, unless it states its own caching" =
  let r headers = { Paw.Http.status = 200; headers; body = "" } in
  Paw.Headers.get (private_unless_set (r [])).headers "cache-control" = Some "private"
  && Paw.Headers.get (private_unless_set (r [ ("Cache-Control", "public, max-age=31536000, immutable") ])).headers "cache-control"
     = Some "public, max-age=31536000, immutable"

(* The session has not been ended, and with [validate_every_request] the account is asked as well. *)
let checked_session t s token =
  Result.bind (token_live t s token) (fun live ->
      if not t.validate_every_request then Ok s
      else
        match t.store.users.find_user_by_id s.uid with
        | Error _ as e -> e
        | Ok (Some u) when is_of_today s live u && user_can_login u.status -> Ok s
        | Ok _ -> Error Invalid_token)

let is_alive t (s : session) token =
  if t.validate_every_request then Result.is_ok (checked_session t s token)
  else
    let ask () = match token_live t s token with Ok _ -> Ok true | Error Invalid_token -> Ok false | Error _ as e -> e in
    Accounts_alive.is t.alive ~sid:s.sid ~since:s.iat ~uid:s.uid ask

let paw t () : Paw.t =
 fun c ->
  match Conn.cookie c t.cookie with
  | None -> c
  | Some token -> (
    match verify_session t token with
    | Error _ -> c
    | Ok s when not (is_alive t s token) -> c
    | Ok s ->
      let c = Conn.assign (Conn.assign c user_id_key (Some s.uid)) session_key (Some s) in
      (* what a signed-in person is answered is theirs: a shared cache must never hand it to another *)
      let c = Conn.before_send c private_unless_set in
      let ctx = auth_context_of_session s in
      (match assurance_of_auth_context ctx with Some assurance -> set_assurance c assurance | None -> c))

let session_lives t ~user_id ~session_id =
  match t.store.tokens.list_for_user user_id ~now:(now ()) with
  | Ok tokens -> List.exists (fun (i : session_info) -> i.session_id = session_id) tokens
  | Error _ -> true

let connects_as t c =
  if anonymous_here c then (None, None)
  else
    let c = paw t () c in
    match auth_context c with
    | None -> (user_id c, None)
    | Some { user_id; session_id; _ } when session_lives t ~user_id ~session_id -> (Some user_id, Some session_id)
    | Some _ -> (None, None)

(* Who gets another way to sign in has to be signed in now, and the store says that. A cookie is good for longer than its session, and
   with a key of their own somebody would stay for good. *)
let signed_in_now t c = fst (connects_as t c)

(* where an anonymous visitor is sent to sign in: [location] (the login page) carrying [next] — the page
   they were on, so {!password_login_paw} (which honours a local [next]) brings them straight back. Only
   for a GET (a POST cannot be replayed by a redirect) and never twice. *)
let sign_in_location c location =
  let carries_next = List.exists (fun (k, _) -> k = "next") (Paw.Http.parse_query (match String.index_opt location '?' with Some i -> String.sub location (i + 1) (String.length location - i - 1) | None -> "")) in
  match Conn.meth c with
  | (Paw.Http.GET | Paw.Http.HEAD) when not carries_next ->
    let here = match Conn.query_string c with "" -> Conn.path c | q -> Conn.path c ^ "?" ^ q in
    location ^ (if String.contains location '?' then "&" else "?") ^ "next=" ^ Paw.Http.percent_encode here
  | _ -> location

let%test "the sign-in redirect carries the page to come back to (GET only, once)" =
  let conn ?(meth = Paw.Http.GET) target =
    let path, query_string = match String.index_opt target '?' with
      | Some i -> (String.sub target 0 i, String.sub target (i + 1) (String.length target - i - 1)) | None -> (target, "") in
    Conn.make (Paw.Http.make_request ~meth ~path ~query_string ())
  in
  sign_in_location (conn "/dashboard") "/login" = "/login?next=%2Fdashboard"
  && sign_in_location (conn "/search?q=x") "/login?x=1" = "/login?x=1&next=%2Fsearch%3Fq%3Dx"
  && sign_in_location (conn ~meth:Paw.Http.POST "/post") "/login" = "/login"
  && sign_in_location (conn "/a") "/login?next=%2Fb" = "/login?next=%2Fb"

let require_user ?redirect () : Paw.t =
 fun c ->
  match user_id c with
  | Some _ -> c
  | None -> (
    match redirect with
    | Some location -> Conn.text ~status:302 (Conn.set_header c "location" (sign_in_location c location)) ""
    | None -> refuse 401 c)

let%test "require_user returns 401 for anonymous requests" =
  let c = require_user () (Conn.make (F.get "/private")) in
  match Conn.resp c with Some r -> r.H.status = 401 | None -> false

(* ---- app-wide role/permission queries + their route guards ---- *)
let has_role t uid role =
  Result.bind (find_required_user t uid) (fun user -> Ok (Roles.mem role user.roles))

(* The scope a permission is evaluated in: app-wide, or within an organization (where the user's active
   membership role counts on top of their global roles). The SAME code-declared {!policy} decides both —
   there is no second RBAC model. *)
type scope = Global | Org of string

let roles_in_scope t uid scope =
  Result.map
    (fun (user : user) ->
      match scope with
      | Global -> user.roles
      | Org org_id -> (
        match t.store.orgs.Org.find_membership ~org_id ~user_id:uid with
        | Some m when Org.is_active_membership m -> (
          match Roles.Role.v m.Org.role with Ok r -> user.roles @ [ r ] | Error _ -> user.roles)
        | _ -> user.roles))
    (find_required_user t uid)

let can_in t uid ~scope permission =
  Result.map (fun roles -> Roles.any_role_allows t.policy ~roles ~permission) (roles_in_scope t uid scope)

let can t uid permission = can_in t uid ~scope:Global permission

(* the two refusals of a role/permission guard: an ANONYMOUS visitor is sent to sign in ([redirect], the
   login page) or gets 401 (sign in first); a SIGNED-IN user without the grant always gets 403 — sending
   them to the login page they just came through would be a loop that explains nothing. Both are
   status-only, so the app's [Paw.Status_pages] brands them (the server says "<code> <reason>" else). *)
let reject_authz c redirect =
  match redirect with
  | Some location -> Conn.text ~status:302 (Conn.set_header c "location" (sign_in_location c location)) ""
  | None -> refuse 401 c

let forbidden c = refuse 403 c

let require_role t ?redirect role () : Paw.t =
 fun c ->
  match user_id c with
  | None -> reject_authz c redirect
  | Some uid -> (
    match has_role t uid role with
    | Ok true -> c
    | Ok false | Error _ -> forbidden c)

let require_permission t ?redirect permission () : Paw.t =
 fun c ->
  match user_id c with
  | None -> reject_authz c redirect
  | Some uid -> (
    match can t uid permission with
    | Ok true -> c
    | Ok false | Error _ -> forbidden c)
