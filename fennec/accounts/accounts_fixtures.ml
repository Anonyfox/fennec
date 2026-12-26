(* What the tests of several modules here share. Nothing of it is in a release. *)

open! Accounts_types
open! Accounts_store

let%fixture hasher : Password.hasher =
  { hash = (fun ~password -> "test$" ^ password);
    verify = (fun ~password ~hash -> hash = "test$" ^ password);
    is_current = (fun ~hash:_ -> true) }

(* Two servers that keep their accounts in one database. What stands in the reference happens after each step that the first one takes in
   the database. *)

let%fixture two_servers () =
  let collections = Hashtbl.create 16 and between = ref ignore in
  let open_collection name =
    if not (Hashtbl.mem collections name) then Hashtbl.add collections name (Backend_dyn.in_memory ());
    Hashtbl.find collections name
  in
  let there = Store.backend ~open_collection () in
  Store.ensure_indexes there;
  let c name =
    let step f x = let answer = f x in !between (); answer in
    let { Collection_store.find_one; find; insert_one; update_one; delete_many } =
      Store.backend_collection (open_collection ("accounts_" ^ name))
    in
    { Collection_store.find_one = step find_one;
      find = step find;
      insert_one = step insert_one;
      update_one = (fun ~filter ~update -> step (fun () -> update_one ~filter ~update) ());
      delete_many = step delete_many }
  in
  let here =
    Collection_store.make ~ensure_indexes:ignore
      { users = c "users"; tokens = c "tokens"; identities = c "identities"; challenges = c "challenges"; passkeys = c "passkeys";
        orgs = c "orgs"; org_memberships = c "org_memberships"; org_invites = c "org_invites"; mfa_enrollments = c "mfa_enrollments";
        scim_connections = c "scim_connections"; scim_users = c "scim_users"; scim_groups = c "scim_groups"; audit = c "audit" }
  in
  (here, there, between)

let%fixture verified_email_key raw =
  match Identity.email ~verified:true raw with
  | Ok key -> key
  | Error e -> failwith (Identity.string_of_error e)

let%fixture active_totp user_id =
  match
    Mfa.enrollment ~now:(fun () -> 10.) ~status:Mfa.Active ~id:("mfa-" ^ user_id) ~user_id
      ~factor:Mfa.Totp ~secret:"SECRET" ~confirmed_at:10. ()
  with
  | Ok enrollment -> enrollment
  | Error e -> failwith (Mfa.string_of_error e)

let%fixture no_code codes = List.find (fun code -> not (List.mem code codes)) [ "000000"; "111111"; "222222"; "333333" ]

let%fixture identity_ok = function Ok x -> x | Error e -> failwith (Identity.string_of_error e)

let%fixture passkey_credential ?(id = "cred-1") user_id =
  Mirage_crypto_rng_unix.use_default ();
  {
    Passkey.id;
    user_id;
    user_handle = "handle-" ^ user_id;
    public_key = X509.Private_key.public (X509.Private_key.generate `P256);
    sign_count = 1l;
    backup_eligible = false;
    backed_up = false;
    transports = [ "internal" ];
    created_at = 1_000.;
    last_used_at = None;
  }

let%fixture same_passkey (a : Passkey.credential) (b : Passkey.credential) =
  a.id = b.id && a.user_id = b.user_id && a.user_handle = b.user_handle
  && X509.Public_key.encode_pem a.public_key = X509.Public_key.encode_pem b.public_key
  && a.sign_count = b.sign_count
  && a.backup_eligible = b.backup_eligible
  && a.backed_up = b.backed_up
  && a.transports = b.transports
  && a.created_at = b.created_at
  && a.last_used_at = b.last_used_at

let%fixture email_helper () =
  let challenge =
    Challenge.make ~secret:"accounts-email-challenge-secret" ~store:(Challenge.memory_store ()) ()
  in
  Email.make ~challenge

let%fixture get ?(headers = []) path = H.make_request ~meth:H.GET ~path ~headers ()

let%fixture post_form path body =
  H.make_request ~meth:H.POST ~path ~headers:[ ("content-type", "application/x-www-form-urlencoded") ] ~body ()

let%fixture finalized c = Conn.apply_before_send c (Option.get (Conn.resp c))

let%fixture cookie_of set_cookie =
  match String.index_opt set_cookie ';' with Some i -> String.sub set_cookie 0 i | None -> set_cookie

let%fixture location r = Paw.Headers.get r.H.headers "location"

(* somebody's browser: it follows an address (a path and a query) with the cookies that it has been given *)

let%fixture browser ?(cookies = []) () =
  let jar = Hashtbl.of_seq (List.to_seq cookies) in
  let keep header =
    let value, until = match String.index_opt header ';' with Some i -> (String.sub header 0 i, header) | None -> (header, "") in
    let i = String.index value '=' in
    let name = String.sub value 0 i in
    if Hunt_unit.contains until "Max-Age=0" then Hashtbl.remove jar name
    else Hashtbl.replace jar name (String.sub value (i + 1) (String.length value - i - 1))
  in
  fun app path query ->
    let cookies = String.concat "; " (Hashtbl.fold (fun name value all -> (name ^ "=" ^ value) :: all) jar []) in
    let r = Paw.run app (H.make_request ~meth:H.GET ~path ~query_string:query ~headers:[ ("cookie", cookies) ] ()) in
    List.iter (fun (name, value) -> if String.lowercase_ascii name = "set-cookie" then keep value) r.H.headers;
    r

let%fixture url_path url =
  match String.index_opt url '?' with
  | None -> url
  | Some i -> String.sub url 0 i

let%fixture url_query url =
  match String.index_opt url '?' with
  | None -> []
  | Some i -> H.parse_query (String.sub url (i + 1) (String.length url - i - 1))

let%fixture relying_party () =
  match Passkey.relying_party ~id:"app.test" ~name:"App" ~origins:[ "https://app.test" ] () with
  | Ok rp -> rp
  | Error e -> failwith (Passkey.string_of_error e)

let%fixture query_param url name =
  match String.index_opt url '?' with
  | None -> None
  | Some i ->
    let query = String.sub url (i + 1) (String.length url - i - 1) in
    List.assoc_opt name (H.parse_query query)

let%fixture oauth_provider () =
  match
    OAuth.provider ~name:"github" ~authorize_url:"https://github.test/authorize" ~client_id:"client"
      ~redirect_uri:"https://app.test/oauth/callback" ()
  with
  | Ok provider -> provider
  | Error e -> failwith (OAuth.string_of_error e)

let%fixture oidc_connection () =
  match
    Oidc.connection ~id:"main" ~issuer:"https://idp.test" ~authorize_url:"https://idp.test/auth"
      ~client_id:"client" ~redirect_uri:"https://app.test/oidc/callback" ~allow_jit:true ()
  with
  | Ok connection -> connection
  | Error e -> failwith (Oidc.string_of_error e)

let%fixture saml_connection () =
  match
    Saml.connection ~id:"okta" ~issuer:"https://idp.test" ~sso_url:"https://idp.test/sso"
      ~entity_id:"sp" ~acs_url:"https://app.test/auth/okta/callback" ()
  with
  | Ok connection -> connection
  | Error e -> failwith (Saml.string_of_error e)
