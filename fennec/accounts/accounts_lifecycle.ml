(* accounts_lifecycle.ml — user / password / email / role / MFA-enrollment / org / identity-link
   lifecycle: creating and mutating the durable account state. These are the engine's write
   operations (create_user, set_username/profile, the email add/remove/replace + verification
   issue/consume, password set/change/reset-core + enrollment-core, role grants, TOTP/backup-code
   enrollment, org create/member/invite, identity link/unlink/merge) and the transactional
   account emails. The session-issuing 'completion' wrappers live in Accounts_login, which sits
   on top of this. Carved verbatim from accounts_base.ml. *)

open Accounts_types
open Accounts_secrets
open Accounts_user
open Accounts_identity_bridge
open Accounts_runtime
open Accounts_request
module%fixture F = Accounts_fixtures

let user_with_defaults ?id ?username ?email ?profile () : user =
  let id = match id with Some id -> id | None -> random_id ~bytes:12 () in
  let t = now () in
  {
    id;
    username = Option.bind username nonblank_opt;
    emails =
      (match Option.bind email nonblank_opt with
      | Some e -> [ { address = normalize_email e; verified = false } ]
      | None -> []);
    roles = [];
    profile;
    services = [];
    created_at = t;
    updated_at = t;
    auth_epoch = 0;
    status = Active;
  }

let validate_password_policy t ?email ?username password =
  match t.password_policy with
  | None -> Ok ()
  | Some policy -> (
    match Password.validate ?email ?username ~policy password with
    | Ok () -> Ok ()
    | Error errors -> Error (Login_rejected (Password.describe_errors errors)))

let ensure_unique t (u : user) =
  match validate_user_shape u with
  | Error _ as e -> e
  | Ok () -> (
    match t.store.users.find_user_by_id u.id with
    | Ok (Some _) -> Error (Store_error ("duplicate user id: " ^ u.id))
    | Error _ as e -> e
    | Ok None ->
      let check_email e =
        let address = normalize_email e.address in
        match t.store.users.find_user_by_email address with
        | Ok None -> Ok ()
        | Ok (Some _) -> Error (Duplicate_email address)
        | Error _ as e -> e
      in
      let check_username name =
        match t.store.users.find_user_by_username name with
        | Ok None -> Ok ()
        | Ok (Some _) -> Error (Duplicate_username name)
        | Error _ as e -> e
      in
      let rec emails = function
        | [] -> Ok ()
        | e :: rest -> Result.bind (check_email e) (fun () -> emails rest)
      in
      Result.bind (emails u.emails) (fun () ->
          match u.username with None -> Ok () | Some name -> check_username name))

let ensure_password_identity t user =
  ignore (t.store.identities.Identity.attach ~created_at:(now ()) ~user_id:user.id (Identity.password ()))

let attach_identity identity_store ?verified_at ~created_at ~user_id key =
  match identity_store.Identity.attach ?verified_at ~created_at ~user_id key with
  | Identity.Attach link | Identity.Already_linked link -> Ok (Some link)
  | Identity.Conflict link ->
    Error (Login_rejected ("Identity already belongs to user " ^ link.Identity.user_id))

(* Every cheap refusal (policy, shape, hooks, a taken username or email) is decided BEFORE the password
   is stretched: the stretch is ~0.25 s of CPU by design, so hashing first made every refused sign-up —
   and every idempotent re-seed of a demo user at boot — pay it for nothing. *)
let create_user t ?id ?username ?email ?password ?profile () =
  let base = user_with_defaults ?id ?username ?email ?profile () in
  Result.bind
    (match List.find_opt (fun e -> Result.is_error (Email.normalize e.address)) base.emails with
    | Some e -> Error (Invalid_user (Printf.sprintf "%S is no email address" e.address))
    | None -> Ok ())
  @@ fun () ->
  let password_ok =
    match password with
    | None -> Ok None
    | Some password -> (
      match t.password_hasher with
      | None -> Error Password_not_configured
      | Some h ->
        Result.map (fun () -> Some (h, password))
          (validate_password_policy t ?email:(primary_email base) ?username:base.username password))
  in
  Result.bind password_ok (fun password_ok ->
      Result.bind (validate_user_shape base) (fun () ->
          Result.bind (run_create_hooks t base) (fun user ->
              let user = normalize_user user in
              Result.bind (ensure_unique t user) (fun () ->
                  let password_hash = Option.map (fun ((h : Password.hasher), password) -> h.hash ~password) password_ok in
                  Result.map
                    (fun user ->
                      Option.iter (fun _ -> ensure_password_identity t user) password_hash;
                      record_audit ~target_user_id:user.id ?mechanism:(Option.map (fun _ -> Audit.Password) password_hash)
                        ~metadata:[ ("kind", "user_create") ] t (Audit.Custom "user_create") Audit.Anonymous
                        Audit.Success;
                      user)
                    (t.store.users.create_user user ~password_hash)))))

let%test "memory_store update rejects duplicate usernames" =
  let store = Accounts_store.memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:F.hasher () in
  match (create_user a ~username:"ada" (), create_user a ~username:"bob" ()) with
  | Ok _, Ok bob -> (
    match store.users.update_user bob.id (fun bob -> Ok { bob with username = Some "ADA" }) with Error (Duplicate_username "ada") -> true | _ -> false)
  | _ -> false

let%test "memory_store update rejects duplicate services on the same user" =
  let store = Accounts_store.memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:F.hasher () in
  match create_user a ~username:"ada" () with
  | Error _ -> false
  | Ok u -> (
    match
      store.users.update_user u.id (fun u ->
          Ok { u with services = [ ("github", Bson.doc [ ("id", Bson.str "1") ]); ("github", Bson.doc [ ("id", Bson.str "2") ]) ] })
    with
    | Error (Invalid_user "Duplicate service: github") -> true
    | _ -> false)

let%test "Store.unavailable lets the framework boot but fails account writes clearly" =
  let store = Accounts_store.Store.unavailable "no mongo configured" in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:F.hasher () in
  match create_user a ~email:"ada@example.com" () with
  | Error (Store_error msg) -> msg = "no mongo configured"
  | _ -> false

let%test "create_user stores a password user" =
  let a = test_accounts () in
  match create_user a ~username:"Ada" ~email:"ADA@example.com" ~password:"pw" () with
  | Ok u -> u.username = Some "Ada" && List.exists (fun e -> e.address = "ada@example.com") u.emails
  | Error _ -> false

let%test "create_user: what is no address makes no account, whose owner could never be reached" =
  let a = test_accounts () in
  let refused email =
    match create_user a ~username:"ada" ~email ~password:"pw" () with
    | Error (Invalid_user why) -> why = Printf.sprintf "%S is no email address" (String.lowercase_ascii email)
    | _ -> false
  in
  List.for_all refused [ "ada"; "ada example.com"; "ada@example.com, bob@example.com"; "ada@example.com>\r\nRCPT TO:<bob@example.com" ]
  && Result.is_ok (create_user a ~username:"ada" ~email:" Ada+shop@example.com " ~password:"pw" ())

let%test "create_user with password fails before persistence when no hasher is configured" =
  let store = Accounts_store.memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store () in
  match create_user a ~username:"ada" ~password:"pw" () with
  | Error Password_not_configured -> store.users.find_user_by_username "ada" = Ok None
  | _ -> false

let%test "create_user passes the initial password hash to the store atomically" =
  let backing = Accounts_store.memory_store () in
  let backing_users = backing.users in
  let password_hash_seen = ref None in
  let users =
    {
      backing_users with
      create_user =
        (fun user ~password_hash ->
          password_hash_seen := password_hash;
          backing_users.create_user user ~password_hash);
    }
  in
  let store =
    {
      backing with
      users;
    }
  in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:F.hasher () in
  match create_user a ~username:"ada" ~password:"pw" () with
  | Ok _ -> !password_hash_seen = Some "test$pw"
  | Error _ -> false

let%test "a refused create_user never stretches the password (the idempotent re-seed costs nothing)" =
  let stretched = ref 0 in
  let counting : Password.hasher =
    { F.hasher with hash = (fun ~password -> incr stretched; F.hasher.hash ~password) }
  in
  let a = make ~secret:"accounts-test-secret" ~store:(Accounts_store.memory_store ()) ~password_hasher:counting () in
  let first = create_user a ~username:"alice" ~email:"alice@example.com" ~password:"pw" () in
  let again = create_user a ~username:"alice" ~email:"alice@example.com" ~password:"pw" () in
  Result.is_ok first && Result.is_error again && !stretched = 1

let%test "duplicate email rejected" =
  let a = test_accounts () in
  let _ = create_user a ~email:"ada@example.com" () in
  match create_user a ~email:"ADA@example.com" () with Error (Duplicate_email "ada@example.com") -> true | _ -> false

let%test "create hook cannot introduce a duplicate email" =
  let a = test_accounts () in
  let _ = create_user a ~email:"ada@example.com" () in
  on_create_user a (fun u -> Ok { u with emails = [ { address = "ADA@example.com"; verified = false } ] });
  match create_user a ~username:"hooked" () with Error (Duplicate_email "ada@example.com") -> true | _ -> false

let%test "create hook can repair an initially duplicate email before insertion" =
  let a = test_accounts () in
  let _ = create_user a ~email:"taken@example.com" () in
  on_create_user a (fun u -> Ok { u with emails = [ { address = "fresh@example.com"; verified = false } ] });
  match create_user a ~email:"taken@example.com" () with
  | Ok u -> List.exists (fun e -> e.address = "fresh@example.com") u.emails
  | Error _ -> false

let%test "create hook cannot leave duplicate emails on the same user" =
  let a = test_accounts () in
  on_create_user a (fun u ->
      Ok
        {
          u with
          emails =
            [
              { address = "ada@example.com"; verified = false };
              { address = "ADA@example.com"; verified = false };
            ];
        });
  match create_user a ~username:"ada" () with Error (Duplicate_email "ada@example.com") -> true | _ -> false

let%test_unit "in every store a password is only set in the place of the one that it was decided by" =
  let on (store_name, (store : store)) =
    let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:F.hasher () in
    let account ?password name = (Result.get_ok (create_user a ~username:name ?password ())).id in
    let ada = account "ada" ~password:"pw" and bob = account "bob" in
    let hash id = Result.get_ok (store.users.password_hash id) in
    let adas = hash ada in
    let sets what id was expected =
      let before = hash id in
      let got = store.users.set_password_hash_and_bump id ~was (Some "new") in
      Hunt_unit.check (store_name ^ ": " ^ what) (got = expected && hash id = if Result.is_ok expected then Some "new" else before)
    in
    sets "another one" ada (Some "other") (Error Invalid_password);
    sets "none, where there is one" ada None (Error Invalid_password);
    sets "one, where there is none" bob adas (Error Invalid_password);
    sets "that one" ada adas (Ok 1);
    sets "none" bob None (Ok 1);
    Hunt_unit.check (store_name ^ ": it is taken away") (store.users.set_password_hash_and_bump bob None = Ok 2 && hash bob = None);
    Hunt_unit.check (store_name ^ ": nobody") (store.users.set_password_hash_and_bump "nobody" ~was:None (Some "new") = Error User_not_found)
  in
  List.iter on [ ("in memory", Accounts_store.memory_store ()); ("in a database", Accounts_store.Store.minimongo ()) ]

let update_existing_user t uid f = t.store.users.update_user uid (fun user -> Ok (normalize_user (f user)))

let set_username t uid username =
  update_existing_user t uid (fun user ->
      { user with username = Option.map normalize_username (Option.bind username nonblank_opt) })

let set_profile t uid profile = update_existing_user t uid (fun user -> { user with profile })

let role_error e = Login_rejected (Roles.string_of_error e)

let role_names_csv roles = String.concat "," (Roles.role_names roles)

let record_role_change t ?request ?actor ~target_user_id ~action ?role ~before ~after () =
  let actor = Option.value ~default:(Audit.System "accounts") actor in
  let metadata =
    [
      ("action", action);
      ("before", role_names_csv before);
      ("after", role_names_csv after);
    ]
    @ match role with None -> [] | Some role -> [ ("role", Roles.Role.name role) ]
  in
  record_audit ?request ~target_user_id ~mechanism:(Audit.Custom_mechanism "roles") ~metadata t
    Audit.Role_change actor Audit.Success

let update_roles t ?actor ?request uid ~action ?role f =
  let before = ref [] in
  let change (user : user) =
    before := user.roles;
    let roles = f user.roles |> Roles.role_names |> Roles.normalize_roles in
    Result.map (fun roles -> normalize_user { user with roles }) (Result.map_error role_error roles)
  in
  Result.map
    (fun (user : user) ->
      if Roles.role_names !before <> Roles.role_names user.roles then
        record_role_change t ?request ?actor ~target_user_id:uid ~action ?role ~before:!before ~after:user.roles ();
      user)
    (t.store.users.update_user uid change)

let set_roles t ?actor ?request uid roles =
  update_roles t ?actor ?request uid ~action:"replace" (fun _ -> roles)

let%test "can_in resolves global and org-scoped roles against the one policy" =
  let policy =
    Roles.policy
      [ Roles.role (Roles.Role.v_exn "support") [ Roles.Permission.v_exn "ticket.read" ];
        Roles.role (Roles.Role.v_exn "admin") [ Roles.Permission.v_exn "billing.write" ] ]
  in
  let a = make ~secret:"accounts-test-secret" ~store:(Accounts_store.Store.minimongo ()) ~password_hasher:F.hasher ~policy () in
  match create_user a ~username:"ada" () with
  | Error _ -> false
  | Ok user ->
    ignore (set_roles a user.id [ Roles.Role.v_exn "support" ]);
    ignore (a.store.orgs.Org.upsert_org (Result.get_ok (Org.org ~id:"acme" ~name:"Acme" ())));
    ignore (a.store.orgs.Org.upsert_membership (Result.get_ok (Org.membership ~org_id:"acme" ~user_id:user.id ~role:"admin" ())));
    let p s = Roles.Permission.v_exn s in
    (* global: the support role grants ticket.read everywhere, but not billing.write *)
    can a user.id (p "ticket.read") = Ok true
    && can a user.id (p "billing.write") = Ok false
    (* in acme: the admin membership grants billing.write AND the global support role still applies *)
    && can_in a user.id ~scope:(Org "acme") (p "billing.write") = Ok true
    && can_in a user.id ~scope:(Org "acme") (p "ticket.read") = Ok true
    (* in another org where they're not a member: only the global role applies *)
    && can_in a user.id ~scope:(Org "other") (p "billing.write") = Ok false

let set_roles_from_strings t ?actor ?request uid roles =
  Result.bind (Result.map_error role_error (Roles.normalize_roles roles)) (set_roles t ?actor ?request uid)

let%test "app-wide roles are typed, stored on users, and mapped from external strings" =
  let store = Accounts_store.Store.minimongo () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:F.hasher () in
  match create_user a ~username:"ada" ~password:"pw" () with
  | Error _ -> false
  | Ok user -> (
    match set_roles_from_strings a ~actor:(Audit.User "admin") user.id [ "Admin"; "support"; "admin" ] with
    | Error _ -> false
    | Ok updated ->
      Roles.role_names updated.roles = [ "admin"; "support" ]
      &&
      match (Accounts_store.Store.users store).find_user_by_id user.id with
      | Ok (Some stored) ->
        let events = Audit.list ~target_user_id:user.id ~kind:Audit.Role_change (Accounts_store.Store.audit store) in
        Roles.role_names stored.roles = [ "admin"; "support" ]
        &&
        (match events with
        | [ event ] ->
          event.actor = Audit.User "admin"
          && List.assoc_opt "action" event.metadata = Some "replace"
          && List.assoc_opt "before" event.metadata = Some ""
          && List.assoc_opt "after" event.metadata = Some "admin,support"
        | _ -> false)
      | _ -> false)

let grant_role t ?actor ?request uid role =
  update_roles t ?actor ?request uid ~action:"grant" ~role (fun roles -> Roles.add role roles)

let email_key address =
  match Identity.email ~verified:true address with
  | Ok key -> Ok key
  | Error e -> Error (Login_rejected (Identity.string_of_error e))

type attached_identity =
  | Attached of Identity.link
  | Already_attached of Identity.link

let attach_identity_for_update identity_store ?verified_at ~created_at ~user_id key =
  match identity_store.Identity.attach ?verified_at ~created_at ~user_id key with
  | Identity.Attach link -> Ok (Attached link)
  | Identity.Already_linked link -> Ok (Already_attached link)
  | Identity.Conflict link ->
    Error (Login_rejected ("Identity already belongs to user " ^ link.Identity.user_id))

let rollback_attached_identity identity_store key = function
  | Already_attached _ -> ()
  | Attached link ->
    ignore (identity_store.Identity.detach ~allow_last:true ~user_id:link.Identity.user_id key)

let restore_detached_identity identity_store key link =
  ignore
    (identity_store.Identity.attach ?verified_at:link.Identity.verified_at
       ~created_at:link.Identity.created_at ~user_id:link.Identity.user_id key)

let update_user_after_attach t key attach uid change =
  Result.bind attach (fun attached ->
      match t.store.users.update_user uid change with
      | Ok user -> Ok user
      | Error _ as e ->
        rollback_attached_identity t.store.identities key attached;
        e)

let detach_identity_for_update identity_store ?allow_last ~user_id key =
  match identity_store.Identity.detach ?allow_last ~user_id key with
  | Identity.Detach link -> Ok (Some link)
  | Identity.Link_not_found -> Ok None
  | Identity.Reject_last_credential -> Error (Login_rejected "Cannot remove the last usable credential")

let update_user_after_detach t key detached uid change =
  Result.bind detached (fun detached ->
      match t.store.users.update_user uid change with
      | Ok user -> Ok user
      | Error _ as e ->
        Option.iter (restore_detached_identity t.store.identities key) detached;
        e)

let ensure_verified_email_available t uid address =
  Result.bind (email_key address) (fun key ->
      match t.store.identities.Identity.find key with
      | Some link when link.Identity.user_id <> uid ->
        Error (Login_rejected ("Email identity already belongs to user " ^ link.user_id))
      | _ -> Ok key)

let add_email t ?(verified = false) uid raw_email =
  match Email.normalize raw_email with
  | Error e -> Error (email_error e)
  | Ok address ->
    let address = Email.address_to_string address in
    let added (user : user) =
      let is_it email = normalize_email email.address = address in
      let known = List.map (fun email -> if is_it email then { address; verified = email.verified || verified } else email) user.emails in
      Ok { user with emails = (if List.exists is_it user.emails then known else known @ [ { address; verified } ]) }
    in
    Result.bind (find_required_user t uid) (fun _ ->
        Result.bind
          (if verified then ensure_verified_email_available t uid address |> Result.map Option.some
           else Ok None)
          (fun key ->
            match key with
            | None -> t.store.users.update_user uid added
            | Some key ->
              let at = now () in
              update_user_after_attach t key
                (attach_identity_for_update t.store.identities ~verified_at:at ~created_at:at
                   ~user_id:uid key)
                uid added))

let%test "verified email attach rolls back when the user update fails" =
  let backing = Accounts_store.memory_store () in
  let fail_update = ref false in
  let users =
    {
      backing.users with
      update_user =
        (fun uid change ->
          if !fail_update then Error (Store_error "forced update failure")
          else backing.users.update_user uid change);
    }
  in
  let store = { backing with users } in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:F.hasher () in
  match create_user a ~username:"ada" ~password:"pw" () with
  | Error _ -> false
  | Ok u ->
    fail_update := true;
    let key = F.verified_email_key "ada@example.com" in
    add_email a ~verified:true u.id "ada@example.com" = Error (Store_error "forced update failure")
    && Option.is_none (store.identities.Identity.find key)
    &&
    match backing.users.find_user_by_id u.id with
    | Ok (Some stored) -> stored.emails = []
    | _ -> false

let remove_email t ?allow_last uid raw_email =
  match Email.normalize raw_email with
  | Error e -> Error (email_error e)
  | Ok address ->
    let address = Email.address_to_string address in
    Result.bind (find_required_user t uid) (fun user ->
        match List.find_opt (fun email -> normalize_email email.address = address) user.emails with
        | None -> Error (Invalid_user "Email is not on this user")
        | Some email ->
          let removed (user : user) = Ok { user with emails = List.filter (fun email -> normalize_email email.address <> address) user.emails } in
          if not email.verified then t.store.users.update_user uid removed
          else
            Result.bind (email_key address) (fun key ->
                update_user_after_detach t key
                  (detach_identity_for_update t.store.identities ?allow_last ~user_id:uid key)
                  uid removed))

(* Email-less users carry no [emailsLower] (sparse-index safety), so removing a user's last email must
   $unset the shadow rather than leave it stale — otherwise the indexed lookup/uniqueness would still match a
   gone address. Proves the address both stops resolving AND frees up for a new account. *)
let%test "unified store: removing the last email clears the indexed shadow (no stale match, address frees up)" =
  let store = Accounts_store.Store.minimongo () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:F.hasher () in
  Accounts_store.Store.ensure_indexes store;
  match create_user a ~username:"bob" ~email:"bob@example.com" () with
  | Error _ -> false
  | Ok user -> (
    match remove_email a user.id "bob@example.com" with
    | Error _ -> false
    | Ok _ ->
      find_by_selector a (By_email "bob@example.com") = Ok None
      && Result.is_ok (create_user a ~username:"carol" ~email:"BOB@example.com" ()))

let replace_email t ?allow_last ?(verified = false) uid ~old_email ~new_email =
  match (Email.normalize old_email, Email.normalize new_email) with
  | Error e, _ | _, Error e -> Error (email_error e)
  | Ok old_address, Ok new_address ->
    let old_address = Email.address_to_string old_address in
    let new_address = Email.address_to_string new_address in
    Result.bind (find_required_user t uid) (fun user ->
        match List.find_opt (fun email -> normalize_email email.address = old_address) user.emails with
        | None -> Error (Invalid_user "Email is not on this user")
        | Some old ->
          Result.bind
            (if verified then ensure_verified_email_available t uid new_address |> Result.map Option.some
             else Ok None)
            (fun new_key ->
              let replaced (user : user) =
                let is one email = normalize_email email.address = one in
                let others = List.filter (fun email -> is old_address email || not (is new_address email)) user.emails in
                let it = { address = new_address; verified } in
                if List.exists (is old_address) others then
                  Ok { user with emails = List.map (fun email -> if is old_address email then it else email) others }
                else Ok { user with emails = others @ [ it ] }
              in
              match (old.verified && old_address <> new_address, new_key) with
              | false, None -> t.store.users.update_user uid replaced
              | false, Some key ->
                let at = now () in
                update_user_after_attach t key
                  (attach_identity_for_update t.store.identities ~verified_at:at ~created_at:at
                     ~user_id:uid key)
                  uid replaced
              | true, Some new_key ->
                let at = now () in
                Result.bind
                  (attach_identity_for_update t.store.identities ~verified_at:at ~created_at:at
                     ~user_id:uid new_key)
                  (fun attached ->
                    match t.store.users.update_user uid replaced with
                    | Error _ as e ->
                      rollback_attached_identity t.store.identities new_key attached;
                      e
                    | Ok user ->
                      Result.bind (email_key old_address) (fun old_key ->
                          match
                            detach_identity_for_update t.store.identities ~allow_last:true
                              ~user_id:uid old_key
                          with
                          | Ok _ -> Ok user
                          | Error _ as e -> e))
              | true, None ->
                Result.bind (email_key old_address) (fun key ->
                    update_user_after_detach t key
                      (detach_identity_for_update t.store.identities ?allow_last ~user_id:uid key)
                      uid replaced)))

let%test "email mutation helpers normalize link and protect usable credentials" =
  let store = Accounts_store.memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:F.hasher () in
  match create_user a ~username:"ada" ~password:"pw" () with
  | Error _ -> false
  | Ok u ->
    let old_key = F.verified_email_key "ada@example.com" in
    let new_key = F.verified_email_key "ada2@example.com" in
    (match add_email a ~verified:true u.id " ADA@example.com " with
    | Error _ -> false
    | Ok user ->
      List.exists (fun email -> email.address = "ada@example.com" && email.verified) user.emails
      && (match replace_email a ~verified:true u.id ~old_email:"ada@example.com" ~new_email:"ADA2@example.com" with
         | Error _ -> false
         | Ok user ->
           List.exists (fun email -> email.address = "ada2@example.com" && email.verified) user.emails
           && Option.is_none (store.identities.Identity.find old_key)
           && Option.is_some (store.identities.Identity.find new_key)
           &&
           match remove_email a u.id "ada2@example.com" with
           | Ok user ->
             not (List.exists (fun email -> email.address = "ada2@example.com") user.emails)
             && Option.is_none (store.identities.Identity.find new_key)
           | Error _ -> false))

(* A new password, or the end of an account, bumps the epoch, and the rows of the tokens go as well: that is what a request asks for.
   The account has been changed by then, so this failing does not undo it. *)
let revoke_all_sessions t uid = ignore (t.store.tokens.revoke_user uid ())

(* The account has changed, which has led to this epoch. The session that did it goes on, and all others end. *)
let end_other_sessions t uid ~epoch current_sid =
  Option.iter (fun sid -> ignore (t.store.tokens.keep ~sid ~epoch)) current_sid;
  Result.map ignore (t.store.tokens.revoke_user uid ?keep:current_sid ())

(* only an account that [is_meant] by then; another one stays as it is *)
let change_user_status t uid ~is_meant status =
  let ( let* ) = Result.bind in
  let changes = ref false in
  let change (user : user) = changes := is_meant user.status; if !changes then { user with status } else user in
  let* user = update_existing_user t uid change in
  if not !changes then Ok user
  else
    let* _ = t.store.users.bump_auth_epoch uid in
    if not (user_can_login status) then revoke_all_sessions t uid;
    let* user = find_required_user t uid in
    record_audit ~target_user_id:uid ~metadata:[ ("status", string_of_user_status status) ] t (Audit.Custom "user_status") (Audit.User uid)
      Audit.Success;
    Ok user

let set_user_status t uid status = change_user_status t uid ~is_meant:(fun _ -> true) status

let suspend_user t uid = set_user_status t uid Suspended
let disable_user t uid = set_user_status t uid Disabled
let restore_user t uid = set_user_status t uid Active
let delete_user t uid = set_user_status t uid Deleted

let set_password t uid ~password =
  match t.password_hasher with
  | None -> Error Password_not_configured
  | Some hasher ->
    match t.store.users.find_user_by_id uid with
    | Error _ as e -> e
    | Ok None -> Error User_not_found
    | Ok (Some user) ->
      Result.bind
        (validate_password_policy t ?email:(primary_email user) ?username:user.username password)
        (fun () ->
          Result.map
            (fun _ ->
              ensure_password_identity t user;
              (* administrative/recovery reset: terminate every existing session *)
              revoke_all_sessions t uid;
              ())
            (t.store.users.set_password_hash_and_bump uid (Some (hasher.hash ~password))))

let%test "set_password uses the store's atomic hash-and-bump operation" =
  let backing = Accounts_store.memory_store () in
  let backing_users = backing.users in
  let atomic_called = ref false in
  let users =
    {
      backing_users with
      set_password_hash_and_bump =
        (fun id ?was hash ->
          atomic_called := true;
          backing_users.set_password_hash_and_bump id ?was hash);
    }
  in
  let store =
    {
      backing with
      users;
    }
  in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:F.hasher () in
  match create_user a ~username:"ada" ~password:"old" () with
  | Error _ -> false
  | Ok u -> set_password a u.id ~password:"new" = Ok () && !atomic_called

let revoke_role t ?actor ?request uid role =
  update_roles t ?actor ?request uid ~action:"revoke" ~role (fun roles -> Roles.remove role roles)

let%test_unit "two changes of one account at the same moment: neither undoes the other" =
  let ok what = function Ok x -> x | Error e -> failwith (what ^ ": " ^ string_of_error e) in
  let admin = Roles.Role.admin and editor = Roles.Role.v_exn "editor" in
  let on (where, here, there) =
    let accounts store = make ~secret:"accounts-test-secret" ~store ~password_hasher:F.hasher () in
    let a = accounts there in
    let found uid = Option.get (ok "find" (there.users.find_user_by_id uid)) in
    (* If [change] reads the account before it writes, [other] happens in between, from its beginning to its end. *)
    let at_once name change other =
      let u = ok "create" (create_user a ~username:name ~email:(name ^ "@example.com") ~password:"pw" ()) in
      ignore (ok "roles" (set_roles a u.id [ admin ]));
      let meanwhile = ref (fun () -> other u.id) in
      let first f x = let answer = f x and now = !meanwhile in meanwhile := ignore; now (); answer in
      let users =
        if here == there then { here.users with find_user_by_id = first here.users.find_user_by_id }
        else { here.users with update_user = (fun uid change -> here.users.update_user uid (first change)) }
      in
      change (accounts { here with users }) u;
      !meanwhile ();
      found u.id
    in
    let check what holds = Hunt_unit.check (where ^ ": " ^ what) holds in
    let another_address b (u : user) = ignore (ok "address" (add_email b u.id ("also-" ^ (List.hd u.emails).address))) in
    let ada = at_once "ada" another_address (fun uid -> ignore (ok "revoke" (revoke_role a uid admin))) in
    check "a role that was taken away stays away" (ada.roles = []);
    check "and the address is there" (List.length ada.emails = 2);
    let bob = at_once "bob" another_address (fun uid -> ignore (ok "disable" (disable_user a uid))) in
    check "an account that was closed stays closed" (bob.status = Disabled);
    let eve = at_once "eve" another_address (fun uid -> ok "password" (set_password a uid ~password:"new")) in
    check "whoever was signed out by a new password stays so" (eve.auth_epoch = 1);
    check "and the new password is the one" (there.users.password_hash eve.id = Ok (Some "test$new"));
    let dan = at_once "dan" (fun b u -> ignore (ok "grant" (grant_role b u.id editor))) (fun uid -> ignore (ok "revoke" (revoke_role a uid admin))) in
    check "of two changes of the roles both count" (dan.roles = [ editor ]);
    ignore (ok "no name" (set_username a ada.id None));
    check "a name that was given up is gone" ((found ada.id).username = None);
    check "and somebody else can have it" (Result.is_ok (create_user a ~username:"ada" ~password:"pw" ()))
  in
  let memory = Accounts_store.memory_store () and database = Accounts_store.Store.minimongo () and here, there, _ = F.two_servers () in
  List.iter on [ ("in memory", memory, memory); ("in a database", database, database); ("two servers", here, there) ]

let change_password t ?current_sid uid ~old_password ~new_password =
  match t.password_hasher with
  | None -> Error Password_not_configured
  | Some hasher ->
    match t.store.users.find_user_by_id uid with
    | Error _ as e -> e
    | Ok None -> Error User_not_found
    | Ok (Some user) -> (
      match t.store.users.password_hash uid with
      | Error _ as e -> e
      | Ok None -> Error Password_not_configured
      | Ok (Some hash) ->
        if not (hasher.verify ~password:old_password ~hash) then Error Invalid_password
        else (
          match validate_password_policy t ?email:(primary_email user) ?username:user.username new_password with
          | Error _ as e -> e
          | Ok () ->
            Result.map
              (fun epoch ->
                ensure_password_identity t user;
                ignore (end_other_sessions t uid ~epoch current_sid);
                record_audit ~target_user_id:uid ~mechanism:Audit.Password t Audit.Password_change
                  (Audit.User uid) Audit.Success;
                ())
              (* only in the place of the one that was right: whoever has had the account taken back meanwhile, by a link, keeps it *)
              (t.store.users.set_password_hash_and_bump uid ~was:(Some hash) (Some (hasher.hash ~password:new_password)))))

let add_service service user =
  match service with
  | None -> Ok user
  | Some (name, doc) ->
    let name = String.trim name in
    Ok (if name = "" then user else { user with services = (name, doc) :: List.remove_assoc name user.services })
let linked_identities t uid =
  Result.bind (find_required_user t uid) (fun _ -> Ok (t.store.identities.Identity.list ~user_id:uid ()))

let%test "password users get a password identity link" =
  let a = test_accounts () in
  match create_user a ~username:"ada" ~password:"pw" () with
  | Error _ -> false
  | Ok u -> (
    match linked_identities a u.id with
    | Error _ -> false
    | Ok links -> List.exists (fun (link : Identity.link) -> Identity.kind link.key = Identity.Password) links)

(* Two servers can each take out one of the last two, and each has seen the other one. So whoever has none left afterwards takes it back. *)
let is_the_last t ?(allow_last = false) uid (link : Identity.link) =
  (not allow_last) && Identity.usable_for_login link.key
  && not (List.exists (fun (l : Identity.link) -> Identity.usable_for_login l.key) (t.store.identities.Identity.list ~user_id:uid ()))
  && match t.store.identities.Identity.attach ?verified_at:link.verified_at ~created_at:link.created_at ~user_id:uid link.key with
     | Identity.Attach _ | Already_linked _ -> true
     | Conflict _ -> false

let unlink_identity t ?allow_last ?current_sid uid key =
  Result.bind (find_required_user t uid) (fun _ ->
      match t.store.identities.Identity.detach ?allow_last ~user_id:uid key with
      | Identity.Detach link when is_the_last t ?allow_last uid link -> Error (Login_rejected "Cannot unlink the last usable credential")
      | Identity.Detach link ->
        (* the link is what counts ([linked_passkey]), and it is gone: this is the rest of it *)
        if Identity.kind key = Identity.Passkey then ignore (t.store.passkeys.Passkey.delete (Identity.subject key));
        Result.map
          (fun epoch ->
            ignore (end_other_sessions t uid ~epoch current_sid);
            record_audit ~target_user_id:uid t Audit.Identity_unlink (Audit.User uid) Audit.Success;
            link)
          (t.store.users.bump_auth_epoch uid)
      | Identity.Link_not_found -> Error (Login_rejected "Identity link not found")
      | Identity.Reject_last_credential -> Error (Login_rejected "Cannot unlink the last usable credential"))

let%test_unit "of the last two ways to sign in one stays, though two servers are asked at once" =
  let store = Accounts_store.memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:F.hasher () in
  let u = Result.get_ok (create_user a ~username:"ada" ()) in
  let key provider = Result.get_ok (Identity.oauth ~provider ~subject:"ada") in
  let github = key "github" and gitlab = key "gitlab" in
  List.iter (fun key -> ignore (store.identities.Identity.attach ~created_at:1. ~user_id:u.id key)) [ github; gitlab ];
  (* a store that decides by what it has read a moment ago, when the other one was still there *)
  let identities = { store.identities with Identity.detach = (fun ?allow_last:_ ~user_id key -> store.identities.Identity.detach ~allow_last:true ~user_id key) } in
  let late = make ~secret:"accounts-test-secret" ~store:{ store with identities } ~password_hasher:F.hasher () in
  Hunt_unit.check "the first goes" (Result.is_ok (unlink_identity late u.id github));
  Hunt_unit.check "the last does not" (Result.is_error (unlink_identity late u.id gitlab));
  Hunt_unit.check "and is there" (List.length (Result.get_ok (linked_identities a u.id)) = 1);
  Hunt_unit.check "unless that is meant" (Result.is_ok (unlink_identity late ~allow_last:true u.id gitlab))

let merge_identities ?current_sid t ~from_user_id ~into_user_id =
  if from_user_id = into_user_id then Error (Invalid_user "Cannot merge a user into itself")
  else
    Result.bind (find_required_user t from_user_id) (fun _ ->
        Result.bind (find_required_user t into_user_id) (fun _ ->
            match t.store.identities.Identity.merge ~from_user_id ~into_user_id with
            | Error conflicts ->
              Error
                (Login_rejected
                   ("Identity merge has "
                   ^ string_of_int (List.length conflicts)
                   ^ " conflicting credential(s)"))
            | Ok plan ->
              Result.bind (t.store.users.bump_auth_epoch from_user_id) (fun _ ->
                  revoke_all_sessions t from_user_id;
                  Result.map
                    (fun epoch ->
                      ignore (end_other_sessions t into_user_id ~epoch current_sid);
                      record_audit ~target_user_id:into_user_id ~metadata:[ ("from_user_id", from_user_id) ] t Audit.Identity_merge
                        (Audit.User into_user_id) Audit.Success;
                      plan)
                    (t.store.users.bump_auth_epoch into_user_id))))

(* ---- addresses that nobody has proved ----

   Anybody can sign up with any address, or type any into their account. So an address that was never proved says nothing about whose an
   account is. Whoever proves that it is theirs, by what was mailed there or by a provider that has checked it, is not to share an account
   with the one who has typed it in, nor to be kept out by them. *)

(* Whoever has set up a second factor protects the account, also from somebody who can read their mail. So such a one is never given away:
   whoever comes is asked for that factor. *)
let has_active_mfa t (user : user) =
  List.exists (fun (enrollment : Mfa.enrollment) -> enrollment.status = Mfa.Active) (t.store.mfa.Mfa.list ~user_id:user.id ())

let is_proved (user : user) = List.exists (fun (email : email) -> email.verified) user.emails
let has_proved (user : user) address = List.exists (fun (e : email) -> e.verified && normalize_email e.address = normalize_email address) user.emails

(* Nobody has ever proved an address of this account, and now somebody has. It may be their own, or the work of somebody who waits in it for
   them. So it is theirs from now on, with all that is in it, and nothing opens it any more that has opened it before; only what a
   directory has linked stays, for that opens nothing. *)
let hand_over t ?was (user : user) address =
  let ( let* ) = Result.bind in
  let uid = user.id in
  let stored answer = Result.map ignore (Result.map_error (fun why -> Store_error why) answer) in
  let all each items = List.fold_left (fun so_far item -> Result.bind so_far (fun () -> each item)) (Ok ()) items in
  let* _ = t.store.users.set_password_hash_and_bump uid ?was None in
  let* _ = t.store.tokens.revoke_user uid () in
  let opened_it (link : Identity.link) = Identity.kind link.key <> Identity.Scim in
  let links = List.filter opened_it (t.store.identities.Identity.list ~user_id:uid ()) in
  List.iter (fun (link : Identity.link) -> ignore (t.store.identities.Identity.detach ~allow_last:true ~user_id:uid link.key)) links;
  let* () = all (fun (c : Passkey.credential) -> stored (t.store.passkeys.Passkey.delete c.id)) (t.store.passkeys.Passkey.list ~user_id:uid ()) in
  let* () = all (fun (e : Mfa.enrollment) -> stored (t.store.mfa.Mfa.delete e.id)) (t.store.mfa.Mfa.list ~user_id:uid ()) in
  let* key = email_key address in
  let at = now () in
  let* user =
    update_user_after_attach t key
      (attach_identity_for_update t.store.identities ~verified_at:at ~created_at:at ~user_id:uid key)
      uid
      (fun user -> Ok { user with emails = [ { address = normalize_email address; verified = true } ]; services = [] })
  in
  record_audit ~target_user_id:uid t (Audit.Custom "account_handed_over") (Audit.User uid) Audit.Success;
  Ok user

let link_identity t ?(now = now) uid (facts : external_identity) =
  Result.bind (find_required_user t uid) (fun _ ->
      let created_at = now () in
      let verified_at = if facts.email_verified || Identity.usable_for_login facts.key then Some created_at else None in
      Result.bind
        (attach_identity t.store.identities ?verified_at ~created_at ~user_id:uid facts.key)
        (fun linked ->
          Result.bind (t.store.users.update_user uid (add_service facts.service)) (fun _ ->
              record_audit ~target_user_id:uid t Audit.Identity_link (Audit.User uid) Audit.Success;
              Ok linked)))

let%test "link_identity attaches a provider to an existing user without issuing a session" =
  let store = Accounts_store.Store.minimongo () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:F.hasher () in
  let key = F.identity_ok (Identity.oauth ~provider:"github" ~subject:"ada") in
  match create_user a ~username:"ada" () with
  | Error _ -> false
  | Ok user -> (
    let facts = external_identity key ~service:("github", Bson.doc [ ("id", Bson.str "ada") ]) in
    match link_identity a ~now:(fun () -> 1_000.) user.id facts with
    | Error _ -> false
    | Ok None -> false
    | Ok (Some link) -> (
      match store.users.find_user_by_id user.id with
      | Error _ | Ok None -> false
      | Ok (Some stored) ->
        link.user_id = user.id
        && (Accounts_store.Store.identities store).find key = Some link
        && List.assoc_opt "github" stored.services = Some (Bson.doc [ ("id", Bson.str "ada") ])))

let link_current_identity t ?now c facts =
  match signed_in_now t c with
  | None -> Error User_not_found
  | Some uid -> link_identity t ?now uid facts

let enroll_totp t ?issuer ?account ?label uid =
  Result.bind (find_required_user t uid) (fun _ ->
      let secret = Mfa.generate_totp_secret () in
      Result.bind
        (Result.map_error (fun e -> Login_rejected (Mfa.string_of_error e))
           (Mfa.totp ?issuer ?account ~secret ()))
        (fun totp ->
          Result.bind
            (Result.map_error (fun e -> Login_rejected (Mfa.string_of_error e))
               (Mfa.enrollment ?label ~id:(random_id ()) ~user_id:uid ~factor:Mfa.Totp
                  ~secret:(seal_mfa_secret t secret) ()))
            (fun enrollment ->
              Result.bind
                (Result.map_error (fun e -> Store_error e) (t.store.mfa.Mfa.upsert enrollment))
                (fun () ->
                  record_audit ~target_user_id:uid ~mechanism:Audit.Mfa t Audit.Mfa_enrollment
                    (Audit.User uid) Audit.Success ~metadata:[ ("status", "pending"); ("factor", "totp") ];
                  Ok { enrollment; totp; provisioning_uri = Mfa.provisioning_uri totp }))))

let mfa_enrollment_error e = Login_rejected (Mfa.string_of_error e)

let replace_mfa_enrollment t ~current next =
  match t.store.mfa.Mfa.replace_if_current ~current next with
  | Ok true -> Ok ()
  | Ok false -> Error (Login_rejected "MFA enrollment changed; retry the verification")
  | Error e -> Error (Store_error e)

let totp_of_enrollment t (enrollment : Mfa.enrollment) =
  match (enrollment.factor, enrollment.secret) with
  | Mfa.Totp, Some sealed -> (
    match unseal_mfa_secret t sealed with
    | None -> Error (Store_error "TOTP enrollment secret could not be opened")
    | Some secret -> Result.map_error mfa_enrollment_error (Mfa.totp ~secret ()))
  | Mfa.Totp, None -> Error (Store_error "TOTP enrollment is missing its secret")
  | _ -> Error (Login_rejected "MFA enrollment is not a TOTP factor")

let confirm_totp_enrollment t ?time id ~code =
  match t.store.mfa.Mfa.find id with
  | None -> Error User_not_found
  | Some enrollment when enrollment.status <> Mfa.Pending ->
    Error (Login_rejected "MFA enrollment is not pending")
  | Some current ->
    Result.bind (totp_of_enrollment t current) (fun totp ->
        Result.bind (Result.map_error mfa_enrollment_error (Mfa.verify_totp ?time totp ~code)) (fun step ->
            let confirmed_at = Option.value time ~default:(now ()) in
            let next =
              { current with status = Mfa.Active; confirmed_at = Some confirmed_at; last_step = Some step }
            in
            Result.bind (replace_mfa_enrollment t ~current next) (fun () ->
                record_audit ~target_user_id:next.user_id ~mechanism:Audit.Mfa t
                  Audit.Mfa_enrollment (Audit.User next.user_id) Audit.Success
                  ~metadata:[ ("status", "active"); ("factor", "totp") ];
                Ok next)))

(* A code has a few digits, and whoever has the password may sign in as often as they like. So the wrong ones count for the account,
   by whatever way they come. *)
let looking_at_a_code t uid check =
  match Throttle.code_allowed t.rate_limit ~account:uid with
  | Error seconds ->
    let minutes = (seconds + 59) / 60 in
    Error (Login_rejected (Printf.sprintf "Too many codes were wrong, try again in %d minute%s" minutes (if minutes = 1 then "" else "s")))
  | Ok () ->
    let answer = check () in
    (match answer with
    | Ok _ -> Throttle.code_fitted t.rate_limit ~account:uid
    | Error e -> record_audit ~target_user_id:uid ~mechanism:Audit.Mfa t Audit.Mfa_step_up (Audit.User uid) (Audit.Failure (string_of_error e)));
    answer

let verify_totp_factor t ?time id ~code =
  match t.store.mfa.Mfa.find id with
  | None -> Error User_not_found
  | Some enrollment when enrollment.status <> Mfa.Active -> Error (Login_rejected "MFA enrollment is not active")
  | Some current ->
    looking_at_a_code t current.user_id @@ fun () ->
    Result.bind (totp_of_enrollment t current) (fun totp ->
        Result.bind
          (Result.map_error mfa_enrollment_error
             (Mfa.verify_totp ?time ?last_step:current.last_step totp ~code))
          (fun step ->
            let next = { current with last_step = Some step } in
            Result.bind (replace_mfa_enrollment t ~current next) (fun () ->
                record_audit ~target_user_id:next.user_id ~mechanism:Audit.Mfa t Audit.Mfa_step_up
                  (Audit.User next.user_id) Audit.Success ~metadata:[ ("factor", "totp") ];
                Ok { user_id = next.user_id; assurance = Mfa.assurance [ Mfa.Totp ] })))

let%test "totp helper lifecycle confirms verifies and rejects replay deterministically" =
  let store = Accounts_store.Store.minimongo () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:F.hasher () in
  match create_user a ~username:"ada" () with
  | Error _ -> false
  | Ok user -> (
    match enroll_totp a ~issuer:"Fennec" ~account:"ada@example.com" user.id with
    | Error _ -> false
    | Ok setup ->
      let code0 = Mfa.totp_code ~time:1_000. setup.totp in
      let code1 = Mfa.totp_code ~time:1_060. setup.totp in
      (match confirm_totp_enrollment a ~time:1_000. setup.enrollment.id ~code:code0 with
      | Error _ -> false
      | Ok confirmed ->
        confirmed.status = Mfa.Active
        && confirmed.confirmed_at = Some 1_000.
        && (match verify_totp_factor a ~time:1_060. confirmed.id ~code:code1 with
           | Error _ -> false
           | Ok verification ->
             verification.user_id = user.id
             && verification.assurance.level = Mfa.Single_factor
	             && verify_totp_factor a ~time:1_060. confirmed.id ~code:code1
	                = Error (Login_rejected "MFA code was already used"))))

let%test "totp verification fails closed when MFA state changed concurrently" =
  let base = Accounts_store.Store.minimongo () in
  let mfa = Accounts_store.Store.mfa base in
  let cas_calls = ref 0 in
  let guarded_mfa =
    {
      mfa with
      Mfa.replace_if_current =
        (fun ~current next ->
          incr cas_calls;
          if !cas_calls = 1 then mfa.Mfa.replace_if_current ~current next else Ok false);
    }
  in
  let store = { base with mfa = guarded_mfa } in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:F.hasher () in
  match create_user a ~username:"ada" () with
  | Error _ -> false
  | Ok user -> (
    match enroll_totp a user.id with
    | Error _ -> false
    | Ok setup ->
      let code0 = Mfa.totp_code ~time:30. setup.totp in
      let code1 = Mfa.totp_code ~time:60. setup.totp in
      (match confirm_totp_enrollment a setup.enrollment.id ~time:30. ~code:code0 with
      | Error _ -> false
      | Ok _ ->
        verify_totp_factor a setup.enrollment.id ~time:60. ~code:code1
        = Error (Login_rejected "MFA enrollment changed; retry the verification")))

let%test "totp enrollment stores a sealed secret and rejects tampering" =
  let store = Accounts_store.Store.minimongo () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:F.hasher () in
  match create_user a ~username:"ada" () with
  | Error _ -> false
  | Ok user -> (
    match enroll_totp a user.id with
    | Error _ -> false
    | Ok setup -> (
      match (Accounts_store.Store.mfa store).find setup.enrollment.id with
      | None -> false
      | Some stored -> (
        match stored.secret with
        | None -> false
        | Some sealed ->
          sealed <> setup.totp.secret
          && String.starts_with ~prefix:"v1." sealed
          &&
          let code = Mfa.totp_code ~time:30. setup.totp in
          Result.is_ok (confirm_totp_enrollment a setup.enrollment.id ~time:30. ~code)
          &&
          match (Accounts_store.Store.mfa store).find setup.enrollment.id with
          | None -> false
          | Some active ->
            let tampered = { active with secret = Some (sealed ^ "x") } in
            Result.is_ok ((Accounts_store.Store.mfa store).upsert tampered)
            && verify_totp_factor a setup.enrollment.id ~time:60.
                 ~code:(Mfa.totp_code ~time:60. setup.totp)
               = Error (Store_error "TOTP enrollment secret could not be opened"))))

let disable_mfa_enrollment t uid id =
  match t.store.mfa.Mfa.find id with
  | None -> Error User_not_found
  | Some enrollment when enrollment.user_id <> uid -> Error User_not_found
  | Some current ->
    let next = { current with status = Mfa.Disabled; disabled_at = Some (now ()) } in
    Result.bind (replace_mfa_enrollment t ~current next) (fun () ->
        record_audit ~target_user_id:uid ~mechanism:Audit.Mfa t Audit.Mfa_enrollment (Audit.User uid)
          Audit.Success ~metadata:[ ("status", "disabled") ];
        Ok next)

let backup_enrollment_id uid = "backup:" ^ uid

let regenerate_backup_codes t ?count ?bytes uid =
  Result.bind (find_required_user t uid) (fun _ ->
      let mfa = mfa_service t in
      Result.bind
        (Result.map_error mfa_enrollment_error (Mfa.generate_backup_codes mfa ?count ?bytes ()))
        (fun generated ->
          Result.bind
            (Result.map_error mfa_enrollment_error
               (Mfa.enrollment ~id:(backup_enrollment_id uid) ~user_id:uid ~factor:Mfa.Backup_code
                  ~status:Mfa.Active ~backup_hashes:generated.hashes ()))
            (fun enrollment ->
              Result.bind
                (Result.map_error (fun e -> Store_error e) (t.store.mfa.Mfa.upsert enrollment))
                (fun () ->
                  record_audit ~target_user_id:uid ~mechanism:Audit.Mfa t Audit.Mfa_enrollment
                    (Audit.User uid) Audit.Success ~metadata:[ ("factor", "backup_code") ];
                  Ok { enrollment; codes = generated.codes }))))

let consume_backup_code t uid ~code =
  match t.store.mfa.Mfa.find (backup_enrollment_id uid) with
  | None -> Error User_not_found
  | Some enrollment when enrollment.status <> Mfa.Active -> Error (Login_rejected "Backup codes are not active")
  | Some current ->
    looking_at_a_code t uid @@ fun () ->
    let mfa = mfa_service t in
    Result.bind
      (Result.map_error mfa_enrollment_error (Mfa.consume_backup_code mfa ~hashes:current.backup_hashes ~code))
      (fun (_, remaining) ->
        let next = { current with backup_hashes = remaining } in
        Result.bind (replace_mfa_enrollment t ~current next) (fun () ->
            record_audit ~target_user_id:uid ~mechanism:Audit.Mfa t Audit.Mfa_step_up (Audit.User uid)
              Audit.Success ~metadata:[ ("factor", "backup_code") ];
            Ok { user_id = uid; assurance = Mfa.assurance [ Mfa.Backup_code ] }))

let%test "backup code helper replaces hashes and consumes each code once" =
  let store = Accounts_store.Store.minimongo () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:F.hasher () in
  match create_user a ~username:"ada" () with
  | Error _ -> false
  | Ok user -> (
    match regenerate_backup_codes a ~count:2 user.id with
    | Error _ -> false
    | Ok setup -> (
      match setup.codes with
      | code :: _ ->
        (match consume_backup_code a user.id ~code with
        | Error _ -> false
        | Ok verification ->
          verification.user_id = user.id
          && verification.assurance.level = Mfa.Single_factor
          && consume_backup_code a user.id ~code = Error (Login_rejected "Incorrect MFA code")
          && Option.fold ~none:false
               ~some:(fun stored -> List.length stored.Mfa.backup_hashes = 1)
               ((Accounts_store.Store.mfa store).find setup.enrollment.id))
      | [] -> false))

let create_org t ?(now = now) ?status ?domains ?policy ~id ~name () =
  Result.bind
    (Result.map_error (fun e -> Login_rejected (Org.string_of_error e)) (Org.org ?status ?domains ?policy ~id ~name ()))
    (fun org ->
      Result.bind (Result.map_error (fun e -> Store_error e) (t.store.orgs.Org.upsert_org org)) (fun () ->
          record_audit ~at:(now ()) ~org_id:org.id ~mechanism:Audit.Org t Audit.Org_policy_change Audit.Anonymous
            Audit.Success ~metadata:[ ("action", "create_org") ];
          Ok org))

let no_such_org = Login_rejected "Organization not found"

let add_org_member t ?(now = now) ?status ?role ?external_id ~org_id ~user_id () =
  match t.store.orgs.Org.find_org org_id with
  | None -> Error no_such_org
  | Some _ ->
    Result.bind (find_required_user t user_id) (fun _ ->
        Result.bind
          (Result.map_error (fun e -> Login_rejected (Org.string_of_error e))
             (Org.membership ~now ?status ?role ?external_id ~org_id ~user_id ()))
          (fun membership ->
            Result.bind
              (Result.map_error (fun e -> Store_error e) (t.store.orgs.Org.upsert_membership membership))
              (fun () ->
                (* deleted meanwhile: whoever deletes it may have looked for its members before this one was there *)
                if t.store.orgs.Org.find_org org_id = None then (
                  ignore (t.store.orgs.Org.delete_membership ~org_id ~user_id);
                  Error no_such_org)
                else (
                  record_audit ~at:(now ()) ~target_user_id:user_id ~org_id ~mechanism:Audit.Org t
                    Audit.Org_policy_change (Audit.User user_id) Audit.Success ~metadata:[ ("action", "add_member") ];
                  Ok membership))))

let invite_hash t token = sha256_hex (signing_secret t ^ "\000accounts-invite\000" ^ token)

(* the outstanding invite for [email] in [org_id], if one is still pending and unexpired *)
let pending_invite t ~now ~org_id email =
  t.store.orgs.Org.list_invites ~org_id ~email ()
  |> List.find_opt (fun (i : Org.invite) -> i.status = Org.Invite_pending && i.expires_at > now ())

let org_audit t ~now ~org_id ?(actor = Audit.Anonymous) ?request ?target_user_id action =
  record_audit ~at:(now ()) ?target_user_id ~org_id ?request ~mechanism:Audit.Org t Audit.Org_policy_change actor
    Audit.Success ~metadata:[ ("action", action) ]

(* Re-inviting the same address while an invite is pending REPLACES it — same row, fresh token, fresh expiry,
   the latest role — so "resend" never piles up duplicates and only the newest link works. *)
let issue_org_invite t ?(now = now) ?actor ?request ?ttl ~org_id ~email ~role () =
  match t.store.orgs.Org.find_org org_id with
  | None -> Error (Login_rejected "Organization not found")
  | Some _ ->
    let token = random_id ~bytes:24 () in
    let id =
      match pending_invite t ~now ~org_id (String.lowercase_ascii (String.trim email)) with
      | Some prior -> prior.id
      | None -> random_id ()
    in
    Result.bind
      (Result.map_error (fun e -> Login_rejected (Org.string_of_error e))
         (Org.invite ~now ?ttl ~id ~org_id ~email ~role ~token_hash:(invite_hash t token) ()))
      (fun invite ->
        Result.bind
          (Result.map_error (fun e -> Store_error e) (t.store.orgs.Org.upsert_invite invite))
          (fun () ->
            org_audit t ~now ?actor ?request ~org_id "issue_invite";
            Ok { invite; token }))

let org_invite_open ?(now = now) (i : Org.invite) = i.status = Org.Invite_pending && i.expires_at > now ()

let accept_org_invite t ?(now = now) token ~user_id =
  Result.bind (find_required_user t user_id) (fun user ->
      match t.store.orgs.Org.find_invite_by_token_hash (invite_hash t token) with
      | None -> Error (Login_rejected "Invite not found")
      | Some invite when invite.status <> Org.Invite_pending -> Error (Login_rejected "Invite is not pending")
      | Some invite when invite.expires_at <= now () -> Error (Login_rejected "Invite has expired")
      | Some invite
        when not (List.exists (fun email -> normalize_email email.address = invite.email) user.emails) ->
        Error (Login_rejected "Invite email does not belong to this user")
      | Some invite -> (
        (* The invite comes first: whoever takes it back at the same moment hears that it is too late, or this one does. *)
        let accept (i : Org.invite) =
          if i.token_hash = invite.token_hash && org_invite_open ~now i then
            Some { i with status = Org.Invite_accepted; accepted_at = Some (now ()) }
          else None
        in
        match t.store.orgs.Org.update_invite invite.id accept with
        | Error e -> Error (Store_error e)
        | Ok None -> Error (Login_rejected "Invite is not pending")
        | Ok (Some _) ->
          let joined = add_org_member t ~now ~role:invite.role ~org_id:invite.org_id ~user_id () in
          (* good for another try, then *)
          if Result.is_error joined then ignore (t.store.orgs.Org.update_invite invite.id (fun _ -> Some invite));
          joined))

let%test "organization invite helper stores only hashes and binds acceptance to the invited email" =
  let store = Accounts_store.Store.minimongo () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:F.hasher () in
  match
    ( create_user a ~email:"ada@example.com" (),
      create_user a ~email:"grace@example.com" (),
      create_org a ~now:(fun () -> 10.) ~id:"acme" ~name:"Acme" () )
  with
  | Ok ada, Ok grace, Ok _ -> (
    match issue_org_invite a ~now:(fun () -> 20.) ~ttl:60. ~org_id:"acme" ~email:"ADA@example.com" ~role:"admin" () with
    | Error _ -> false
    | Ok issued ->
      issued.token <> issued.invite.token_hash
      && (Accounts_store.Store.orgs store).find_invite issued.invite.id = Some issued.invite
      && accept_org_invite a ~now:(fun () -> 30.) issued.token ~user_id:grace.id
         = Error (Login_rejected "Invite email does not belong to this user")
      &&
      match accept_org_invite a ~now:(fun () -> 30.) issued.token ~user_id:ada.id with
      | Error _ -> false
      | Ok membership ->
        membership.org_id = "acme"
        && membership.user_id = ada.id
        && membership.role = "admin"
        && Option.fold ~none:false
             ~some:(fun invite ->
               invite.Org.status = Org.Invite_accepted && invite.accepted_at = Some 30.)
             ((Accounts_store.Store.orgs store).find_invite issued.invite.id))
  | _ -> false

let%test "helper audit events never include raw invite tokens or MFA backup codes" =
  let store = Accounts_store.Store.minimongo () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:F.hasher () in
  match
    ( create_user a ~email:"ada@example.com" (),
      create_org a ~id:"acme" ~name:"Acme" (),
      create_user a ~username:"grace" () )
  with
  | Ok ada, Ok _, Ok grace -> (
    match
      ( issue_org_invite a ~org_id:"acme" ~email:"ada@example.com" ~role:"member" (),
        regenerate_backup_codes a ~count:1 grace.id )
    with
    | Ok invite, Ok backup ->
      let _ = accept_org_invite a invite.token ~user_id:ada.id in
      let raw_values = invite.token :: backup.codes in
      let metadata_values =
        Audit.list (Accounts_store.Store.audit store)
        |> List.concat_map (fun event -> List.map snd event.Audit.metadata)
      in
      List.for_all (fun raw -> not (List.exists (String.equal raw) metadata_values)) raw_values
    | _ -> false)
  | _ -> false

let find_org_invite t token = t.store.orgs.Org.find_invite_by_token_hash (invite_hash t token)

let org_invites t ?(now = now) org_id =
  t.store.orgs.Org.list_invites ~org_id ()
  |> List.filter (fun (i : Org.invite) -> i.status = Org.Invite_pending && i.expires_at > now ())

let%test "re-inviting an address replaces its pending invite: one row, only the newest link works" =
  List.for_all
    (fun store ->
      let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:F.hasher () in
      match (create_user a ~email:"ada@example.com" (), create_org a ~id:"acme" ~name:"Acme" ()) with
      | Ok ada, Ok _ -> (
        match
          ( issue_org_invite a ~org_id:"acme" ~email:"ada@example.com" ~role:"member" (),
            issue_org_invite a ~org_id:"acme" ~email:"ADA@example.com" ~role:"admin" () )
        with
        | Ok first, Ok second ->
          first.invite.id = second.invite.id
          && List.length (org_invites a "acme") = 1
          && find_org_invite a first.token = None
          && Option.map (fun (i : Org.invite) -> (i.role, org_invite_open i)) (find_org_invite a second.token) = Some ("admin", true)
          && accept_org_invite a first.token ~user_id:ada.id = Error (Login_rejected "Invite not found")
          && Result.is_ok (accept_org_invite a second.token ~user_id:ada.id)
          && Option.map (fun (i : Org.invite) -> (i.status, org_invite_open i)) (find_org_invite a second.token)
             = Some (Org.Invite_accepted, false)
          && org_invites a "acme" = []
        | _ -> false)
      | _ -> false)
    [ Accounts_store.Store.memory (); Accounts_store.Store.minimongo () ]

let revoke_org_invite t ?(now = now) ?actor ?request id =
  let take_back (i : Org.invite) =
    if i.status = Org.Invite_pending then Some { i with status = Org.Invite_revoked; revoked_at = Some (now ()) } else None
  in
  match t.store.orgs.Org.update_invite id take_back with
  | Error e -> Error (Store_error e)
  | Ok (Some invite) ->
    org_audit t ~now ?actor ?request ~org_id:invite.org_id "revoke_invite";
    Ok invite
  | Ok None ->
    let is_there = t.store.orgs.Org.find_invite id <> None in
    Error (Login_rejected (if is_there then "Invite is not pending" else "Invite not found"))

let%test "an invite can be revoked, and an expired one is no longer open" =
  let a = make ~secret:"accounts-test-secret" ~store:(Accounts_store.Store.minimongo ()) ~password_hasher:F.hasher () in
  match (create_org a ~id:"acme" ~name:"Acme" (), create_org a ~id:"dune" ~name:"Dune" ()) with
  | Ok _, Ok _ -> (
    match
      ( issue_org_invite a ~org_id:"acme" ~email:"kit@example.com" ~role:"member" (),
        issue_org_invite a ~now:(fun () -> 0.) ~ttl:10. ~org_id:"dune" ~email:"kit@example.com" ~role:"member" () )
    with
    | Ok live, Ok old ->
      Option.map (org_invite_open ~now:(fun () -> 20.)) (find_org_invite a old.token) = Some false
      && Option.map (org_invite_open ~now:(fun () -> 5.)) (find_org_invite a old.token) = Some true
      && Result.is_ok (revoke_org_invite a live.invite.id)
      && Option.map (fun (i : Org.invite) -> (i.status, org_invite_open i)) (find_org_invite a live.token) = Some (Org.Invite_revoked, false)
      && find_org_invite a "never-issued" = None
      && revoke_org_invite a live.invite.id = Error (Login_rejected "Invite is not pending")
    | _ -> false)
  | _ -> false

let audit_log t ?target_user_id ?org_id ?kind () = Audit.list ?target_user_id ?org_id ?kind t.store.audit

let org_membership t ~org_id user_id =
  match t.store.orgs.Org.find_membership ~org_id ~user_id with
  | Some m when Org.is_active_membership m -> Some m
  | _ -> None

let set_org_member_role t ?(now = now) ?(actor = Audit.Anonymous) ?request ~org_id ~user_id role =
  Result.bind (Result.map_error (fun e -> Login_rejected (Org.string_of_error e)) (Org.normalize_role role)) (fun role ->
      let give (m : Org.membership) = Some { m with role; updated_at = Some (now ()) } in
      match t.store.orgs.Org.update_membership ~org_id ~user_id give with
      | Error e -> Error (Store_error e)
      | Ok None -> Error (Login_rejected "Not a member of this organization")
      | Ok (Some m) ->
        record_audit ~at:(now ()) ~target_user_id:user_id ~org_id ?request ~mechanism:Audit.Org t Audit.Role_change
          actor Audit.Success ~metadata:[ ("role", role) ];
        Ok m)

let remove_org_member t ?(now = now) ?actor ?request ~org_id ~user_id () =
  match t.store.orgs.Org.delete_membership ~org_id ~user_id with
  | Ok true -> org_audit t ~now ?actor ?request ~org_id ~target_user_id:user_id "remove_member"; Ok ()
  | Ok false -> Error (Login_rejected "Not a member of this organization")
  | Error e -> Error (Store_error e)

(* the org, its memberships and every invite (pending or not) — one call, so a deleted tenant leaves no
   member who can still resolve it, nor a link that still joins it. Inside a workflow it is one atomic unit
   with the app's own cascade. *)
let delete_org t ?(now = now) ?actor ?request id =
  let orgs = t.store.orgs in
  match orgs.Org.find_org id with
  | None -> Error (Login_rejected "Organization not found")
  | Some _ ->
    let rec each f = function [] -> Ok () | x :: rest -> Result.bind (f x) (fun _ -> each f rest) in
    let without_people () =
      Result.bind (each (fun (m : Org.membership) -> orgs.Org.delete_membership ~org_id:id ~user_id:m.user_id) (orgs.Org.list_memberships ~org_id:id ()))
        (fun () -> each (fun (i : Org.invite) -> orgs.Org.delete_invite i.id) (orgs.Org.list_invites ~org_id:id ()))
    in
    (* and once more for whoever joined until it was gone *)
    let removed = Result.bind (without_people ()) (fun () -> Result.bind (orgs.Org.delete_org id) (fun _ -> without_people ())) in
    match removed with
    | Ok _ -> org_audit t ~now ?actor ?request ~org_id:id "delete_org"; Ok ()
    | Error e -> Error (Store_error e)

let find_org t id = t.store.orgs.Org.find_org id
let org_members t org_id = t.store.orgs.Org.list_memberships ~org_id ()
let user_orgs t user_id = Org.active_memberships ~user_id (t.store.orgs.Org.list_memberships ~user_id ())

let%test "members: list, a user's orgs, change a role, remove; deleting the org takes its members and invites" =
  let store = Accounts_store.Store.minimongo () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:F.hasher () in
  match
    ( create_user a ~email:"ada@example.com" (),
      create_user a ~email:"grace@example.com" (),
      create_org a ~id:"acme" ~name:"Acme" (),
      create_org a ~id:"dune" ~name:"Dune" () )
  with
  | Ok ada, Ok grace, Ok _, Ok _ ->
    let _ = add_org_member a ~role:"owner" ~org_id:"acme" ~user_id:ada.id () in
    let _ = add_org_member a ~role:"member" ~org_id:"acme" ~user_id:grace.id () in
    let _ = add_org_member a ~role:"member" ~org_id:"dune" ~user_id:ada.id () in
    let _ = issue_org_invite a ~org_id:"acme" ~email:"kit@example.com" ~role:"member" () in
    let roles org = List.map (fun (m : Org.membership) -> (m.user_id, m.role)) (org_members a org) |> List.sort compare in
    let orgs_of u = List.map (fun (m : Org.membership) -> m.org_id) (user_orgs a u) |> List.sort compare in
    roles "acme" = List.sort compare [ (ada.id, "owner"); (grace.id, "member") ]
    && orgs_of ada.id = [ "acme"; "dune" ]
    && Option.map (fun (m : Org.membership) -> m.role) (org_membership a ~org_id:"acme" grace.id) = Some "member"
    && org_membership a ~org_id:"dune" grace.id = None
    && Result.is_ok (set_org_member_role a ~org_id:"acme" ~user_id:grace.id "owner")
    && roles "acme" = List.sort compare [ (ada.id, "owner"); (grace.id, "owner") ]
    && set_org_member_role a ~org_id:"dune" ~user_id:grace.id "owner" = Error (Login_rejected "Not a member of this organization")
    && Result.is_ok (remove_org_member a ~org_id:"acme" ~user_id:grace.id ())
    && roles "acme" = [ (ada.id, "owner") ]
    && Result.is_ok (delete_org a ~actor:(Audit.User ada.id) "acme")
    && List.exists
         (fun (e : Audit.event) -> e.org_id = Some "acme" && e.actor = Audit.User ada.id && List.mem ("action", "delete_org") e.metadata)
         (Audit.list (Accounts_store.Store.audit store))
    && find_org a "acme" = None
    && org_members a "acme" = []
    && (Accounts_store.Store.orgs store).list_invites ~org_id:"acme" () = []
    && orgs_of ada.id = [ "dune" ]
  | _ -> false

let user_has_email user address =
  let address = Email.address_to_string address in
  List.exists (fun e -> normalize_email e.address = address) user.emails

let issue_email_verification t ?ttl uid raw_email =
  match Email.normalize raw_email with
  | Error e -> Error (email_error e)
  | Ok address -> (
    match find_required_user t uid with
    | Error _ as e -> e
    | Ok user ->
      if not (user_has_email user address) then Error (Invalid_user "Email is not on this user")
      else
        let email = email_service t ?ttl () in
        Result.map_error email_error (Email.issue_verification email (Email.binding ~user_id:uid address)))

let%test "issue_email_verification rejects an address outside the user record" =
  let a = test_accounts () in
  match create_user a ~username:"ada" ~email:"ada@example.com" ~password:"pw" () with
  | Error _ -> false
  | Ok u ->
    issue_email_verification a u.id "other@example.com" = Error (Invalid_user "Email is not on this user")

let mark_email_verified address (user : user) =
  let address = Email.address_to_string address in
  let is_it (email : email) = normalize_email email.address = address in
  if List.exists is_it user.emails then
    Ok { user with emails = List.map (fun email -> if is_it email then { address; verified = true } else email) user.emails }
  else Error (Invalid_user "Email is not on this user")

let verified_email_key address =
  match Identity.email ~verified:true (Email.address_to_string address) with
  | Ok key -> Ok key
  | Error e -> Error (Login_rejected (Identity.string_of_error e))

let verify_email t token =
  let email = email_service t () in
  match Email.consume_verification email token with
  | Error e -> Error (email_error e)
  | Ok record -> (
    match (record.Challenge.metadata.user_id, record.Challenge.metadata.email) with
    | None, _ -> Error (Login_rejected "Email verification did not bind a user")
    | _, None -> Error (Login_rejected "Email verification did not bind an email address")
    | Some uid, Some raw_email -> (
      match Email.normalize raw_email with
      | Error e -> Error (email_error e)
      | Ok address ->
        let verified = mark_email_verified address in
        Result.bind (Result.bind (find_required_user t uid) verified) (fun _ ->
            Result.bind (verified_email_key address) (fun key ->
                let created_at = now () in
                Result.map
                  (fun user ->
                    record_audit ~target_user_id:uid ~mechanism:Audit.Email t Audit.Email_verification (Audit.User uid) Audit.Success;
                    user)
                  (update_user_after_attach t key
                     (attach_identity_for_update t.store.identities ~verified_at:created_at ~created_at ~user_id:uid key)
                     uid verified)))))

let%test "verify_email marks the user email verified and attaches a verified identity" =
  let store = Accounts_store.memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:F.hasher () in
  match create_user a ~username:"ada" ~email:"ADA@example.com" ~password:"pw" () with
  | Error _ -> false
  | Ok u -> (
    match issue_email_verification a u.id "ada@example.com" with
    | Error _ -> false
    | Ok issued -> (
      match verify_email a issued.Email.token with
      | Error _ -> false
      | Ok updated ->
        let key = match Identity.email ~verified:true "ada@example.com" with Ok key -> key | Error _ -> assert false in
        let email_verified =
          List.exists (fun e -> e.address = "ada@example.com" && e.verified) updated.emails
        in
        let linked =
          match store.identities.Identity.find key with Some link -> link.user_id = u.id | None -> false
        in
        updated.id = u.id && email_verified && linked))

let%test "email mutation rejects removing the last usable credential" =
  let store = Accounts_store.memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:F.hasher () in
  match create_user a ~username:"ada" ~email:"ada@example.com" () with
  | Error _ -> false
  | Ok u -> (
    match issue_email_verification a u.id "ada@example.com" with
    | Error _ -> false
    | Ok issued -> (
      match verify_email a issued.token with
      | Error _ -> false
      | Ok _ -> remove_email a u.id "ada@example.com" = Error (Login_rejected "Cannot remove the last usable credential")))

let%test "verified email detach rolls back when the user update fails" =
  let backing = Accounts_store.memory_store () in
  let fail_update = ref false in
  let users =
    {
      backing.users with
      update_user =
        (fun uid change ->
          if !fail_update then Error (Store_error "forced update failure")
          else backing.users.update_user uid change);
    }
  in
  let store = { backing with users } in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:F.hasher () in
  match create_user a ~username:"ada" ~email:"ada@example.com" ~password:"pw" () with
  | Error _ -> false
  | Ok u -> (
    match issue_email_verification a u.id "ada@example.com" with
    | Error _ -> false
    | Ok issued -> (
      match verify_email a issued.token with
      | Error _ -> false
      | Ok _ ->
        let key = F.verified_email_key "ada@example.com" in
        fail_update := true;
        remove_email a u.id "ada@example.com" = Error (Store_error "forced update failure")
        &&
        match store.identities.Identity.find key with
        | Some link -> link.user_id = u.id
        | None -> false))

let%test "unlink_identity rejects the last usable credential" =
  let store = Accounts_store.memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:F.hasher () in
  match create_user a ~username:"ada" ~email:"ada@example.com" () with
  | Error _ -> false
  | Ok u -> (
    match issue_email_verification a u.id "ada@example.com" with
    | Error _ -> false
    | Ok issued -> (
      match verify_email a issued.token with
      | Error _ -> false
      | Ok _ ->
        let key = match Identity.email ~verified:true "ada@example.com" with Ok key -> key | Error _ -> assert false in
        unlink_identity a u.id key = Error (Login_rejected "Cannot unlink the last usable credential")))

(* What a link for a new password remembers of the one that was there when it was sent. It is only good in the place of that one: a second
   link, or one that lay in a mailbox when its owner had already changed the password, sets none. *)
let mark_of_password = function None -> "none" | Some hash -> String.sub (sha256_hex hash) 0 32

let issue_password_reset t ?ttl raw_email =
  match Email.normalize raw_email with
  | Error e -> Error (email_error e)
  | Ok address -> (
    let email = Email.address_to_string address in
    let with_its_hash = function None -> Ok None | Some (u : user) -> Result.map (fun hash -> Some (u, hash)) (t.store.users.password_hash u.id) in
    match Result.bind (t.store.users.find_user_by_email email) with_its_hash with
    | Error _ as e -> e
    | Ok None -> Ok None
    (* only typed in: a slip would open the account to whoever has that address *)
    | Ok (Some (user, _)) when is_proved user && not (has_proved user email) -> Ok None
    | Ok (Some (user, hash)) ->
      let challenges = challenge_service t ?ttl () in
      let data = [ ("password", Bson.str (mark_of_password hash)) ] in
      let metadata = { Challenge.empty_metadata with user_id = Some user.id; email = Some email; data } in
      Result.map_error
        (fun e -> Login_rejected (Challenge.string_of_error e))
        (Challenge.create challenges ~purpose:Challenge.Password_reset ~metadata ())
      |> Result.map (fun issued ->
             Some ({ token = issued.Challenge.token; record = issued.record; user } : password_reset)))

let%test "issue_password_reset is non-enumerating for missing email" =
  let a = test_accounts () in
  issue_password_reset a "missing@example.com" = Ok None

(* Whether a password may be the one that a link is for. This comes before the link is used up: whoever hears that it is too short has to
   be able to try again. What is wrong with a link that is none, [consume] says. *)
let validate_password_for t challenges ~purpose token password =
  let record = Result.to_option (Challenge.about challenges ~purpose token) in
  match Option.map (find_required_user t) (Option.bind record (fun r -> r.metadata.user_id)) with
  | Some (Ok user) -> validate_password_policy t ?email:(primary_email user) ?username:user.username password
  | Some (Error _) | None -> Ok ()

(* A link was sent to an address, and it is good for as long as that is one of the account: who has taken one off, for its mailbox is not
   theirs any more, need not fear what lies in there. *)
let still_reaches (record : Challenge.record) (user : user) =
  let is_it address (email : email) = normalize_email email.address = normalize_email address in
  match record.metadata.email with
  | Some address when not (List.exists (is_it address) user.emails) -> Error (Login_rejected "The link was sent to an address that is not on this account any more")
  | _ -> Ok ()

(* Sets the password that somebody has chosen by a link, in the place of the one that [was] there. The link was mailed to an address, so
   whoever has it proves that address, too. *)
let set_password_by_link t (record : Challenge.record) (user : user) ~was hash =
  let ( let* ) = Result.bind in
  let* was =
    match record.metadata.email with
    | Some address when not (is_proved user || has_active_mfa t user) -> Result.map (fun _ -> None) (hand_over t ~was user address)
    | _ -> Ok was
  in
  Result.map ignore (t.store.users.set_password_hash_and_bump user.id ~was (Some hash))

let reset_password_user t token ~password =
  match t.password_hasher with
  | None -> Error Password_not_configured
  | Some hasher ->
    let ( let* ) = Result.bind in
    let challenges = challenge_service t () in
    let* () = validate_password_for t challenges ~purpose:Challenge.Password_reset token password in
    let* record =
      Result.map_error
        (fun e -> Login_rejected (Challenge.string_of_error e))
        (Challenge.consume challenges ~purpose:Challenge.Password_reset token)
    in
    let* uid = Option.to_result ~none:(Login_rejected "Password reset did not bind a user") record.metadata.user_id in
    let* user = find_required_user t uid in
    let* () = still_reaches record user in
    let* was = t.store.users.password_hash uid in
    let too_late = Error (Login_rejected "The password was changed after this link was sent") in
    let* () =
      if List.assoc_opt "password" record.metadata.data <> Some (Bson.str (mark_of_password was)) then too_late
      else match set_password_by_link t record user ~was (hasher.hash ~password) with Error Invalid_password -> too_late | other -> other
    in
    let* user = find_required_user t uid in
    ensure_password_identity t user;
    (* a reset is a security action: terminate every pre-existing session *)
    revoke_all_sessions t uid;
    record_audit ~target_user_id:uid ~mechanism:Audit.Password t Audit.Password_reset (Audit.User uid) Audit.Success;
    Ok user

let issue_enrollment t ?ttl uid =
  Result.bind (find_required_user t uid) (fun user ->
      match t.store.users.password_hash uid with
      | Error _ as e -> e
      | Ok (Some _) -> Error (Login_rejected "User already has a password")
      | Ok None ->
        let challenges = challenge_service t ?ttl () in
        let metadata =
          {
            Challenge.empty_metadata with
            user_id = Some uid;
            email = primary_email user;
            data = [ ("kind", Bson.str "enrollment") ];
          }
        in
        Result.map_error
          (fun e -> Login_rejected (Challenge.string_of_error e))
          (Challenge.create challenges ~purpose:Challenge.Recovery ~metadata ())
        |> Result.map (fun issued ->
               ({ token = issued.Challenge.token; record = issued.record; user } : enrollment)))

let consume_enrollment challenges token =
  match Challenge.consume challenges ~purpose:Challenge.Recovery token with
  | Error e -> Error (Login_rejected (Challenge.string_of_error e))
  | Ok record -> (
    match (record.Challenge.metadata.user_id, List.assoc_opt "kind" record.Challenge.metadata.data) with
    | Some uid, Some (Bson.String "enrollment") -> Ok (uid, record)
    | _ -> Error (Login_rejected "Enrollment token did not bind a user"))

(* ---- delivering the account emails — Meteor's Accounts.sendVerificationEmail / sendResetPasswordEmail /
   sendEnrollmentEmail. Each issues the challenge, builds the action URL (base = Paw.Url.base () — FENNEC_URL, else
   the primary endpoint's dev port or production host; pass [~link] for a custom route), renders the configured template, and leaves the
   mail to the outbox: nobody waits for the mail server, and none is lost while it is away. Errors come back as a human string. ---- *)

(* the primary endpoint's public base (Paw.Url: FENNEC_URL, else the real dev port / production host) *)
let mail_base_url () = Paw.Url.base ()

(* RFC 3986 percent-encoding of the token for a query value (challenge tokens are opaque strings) *)
let pct_encode s =
  let b = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      match c with
      | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '-' | '.' | '_' | '~' -> Buffer.add_char b c
      | c -> Buffer.add_string b (Printf.sprintf "%%%02X" (Char.code c)))
    s;
  Buffer.contents b

let default_link path ~token = mail_base_url () ^ path ^ "?token=" ^ pct_encode token

let deliver t (select : Mailer.templates -> Mailer.template) ~email ~url =
  match t.email_templates with
  | None -> Error "Accounts: email templates not configured (call set_email_templates first)"
  | Some tpls -> (
    let msg = Mailer.message ~from:tpls.Mailer.from ~site_name:tpls.Mailer.site_name (select tpls) ~email ~url in
    match Fennec_mail.send_later msg with Ok () -> Ok () | Error e -> Error (Fennec_mail.string_of_error e))

let send_verification_email t ?(link = default_link "/verify-email") uid =
  match find_required_user t uid with
  | Error e -> Error (string_of_error e)
  | Ok user -> (
    match primary_email user with
    | None -> Error "Accounts: user has no email address to verify"
    | Some email -> (
      match issue_email_verification t ~ttl:t.config.verify_token_lifetime uid email with
      | Error e -> Error (string_of_error e)
      | Ok issued ->
        deliver t (fun tp -> tp.Mailer.verify_email) ~email ~url:(link ~token:(Challenge.token_to_string issued.Email.token))))

let%test "send_verification_email renders the template and delivers via the ambient transport" =
  let has hay sub =
    let hl = String.length hay and sl = String.length sub in
    let rec go i = i + sl <= hl && (String.sub hay i sl = sub || go (i + 1)) in
    sl = 0 || go 0
  in
  let tr, sent = Fennec_mail.capture () in
  Fennec_mail.set_transport tr;
  let a = make ~secret:"accounts-test-secret-mail" ~store:(Accounts_store.memory_store ()) ~password_hasher:F.hasher () in
  set_email_templates a (Mailer.default ~site_name:"Acme" ~from:(Fennec_mail.Address.v ~name:"Acme" "no-reply@acme.test") ());
  match create_user a ~username:"ada" ~email:"ada@example.com" ~password:"pw" () with
  | Error _ -> false
  | Ok user -> (
    match send_verification_email a ~link:(fun ~token -> "https://acme.test/v/" ^ token) user.id with
    | Error _ -> false
    | Ok () -> (
      match sent () with
      | [ m ] ->
        List.exists (fun (ad : Fennec_mail.Address.t) -> ad.email = "ada@example.com") m.Fennec_mail.to_
        && m.Fennec_mail.from.email = "no-reply@acme.test"
        && has m.Fennec_mail.subject "Acme"
        && has (Option.value m.Fennec_mail.text ~default:"") "https://acme.test/v/"
        && (match m.Fennec_mail.html with Some h -> has h "https://acme.test/v/" | None -> false)
      | _ -> false))

(* a visitor who has asked for a mail is not told why there is none *)
let tell_unless_sent = function
  | Ok _ -> ()
  | Error why -> Printf.eprintf "[accounts] a mail could not be sent: %s\n%!" why

(* Meteor's Accounts.createUserVerifyingEmail: create the user, then send a verification email to that
   address in one step. The user IS created on success; delivery is best-effort (a failure does not undo
   the user — they can re-request verification), so the caller sees the [create_user] error type. *)
let create_user_verifying_email t ?id ?username ~email ?password ?profile ?link () =
  Result.map
    (fun user ->
      tell_unless_sent (send_verification_email t ?link user.id);
      user)
    (create_user t ?id ?username ~email ?password ?profile ())

let%test "create_user_verifying_email creates the user AND sends one verification email" =
  let tr, sent = Fennec_mail.capture () in
  Fennec_mail.set_transport tr;
  let a = make ~secret:"accounts-test-secret-cuve" ~store:(Accounts_store.memory_store ()) ~password_hasher:F.hasher () in
  set_email_templates a (Mailer.default ~site_name:"Acme" ~from:(Fennec_mail.Address.v ~name:"Acme" "no-reply@acme.test") ());
  ( match create_user_verifying_email a ~username:"ada" ~email:"ada@example.com" ~password:"pw" () with
  | Error _ -> false
  | Ok user ->
    user.username = Some "ada"
    && ( match sent () with
       | [ m ] -> List.exists (fun (ad : Fennec_mail.Address.t) -> ad.email = "ada@example.com") m.Fennec_mail.to_
       | _ -> false ) )

(* What is done for an account takes a few milliseconds more than looking in vain for one, and that could be measured: so nobody has an
   answer before fifty. Without a loop, as in a script, there is nobody who waits for one. *)
let in_even_time work =
  match Eio.Fiber.check () with
  | () -> fst (Eio.Fiber.pair work (fun () -> Eio_unix.sleep 0.05))
  | exception Effect.Unhandled _ -> work ()

(* non-enumerating: neither the answer nor the time that it takes reveals whether the address has an account *)
let send_reset_password_email t ?(link = default_link "/reset-password") email =
  in_even_time @@ fun () ->
  if Result.is_error (Email.normalize email) then Ok ()
  else
    match issue_password_reset t ~ttl:t.config.reset_token_lifetime email with
    | Error e -> Error (string_of_error e)
    | Ok None -> Ok ()
    | Ok (Some pr) -> deliver t (fun tp -> tp.Mailer.reset_password) ~email ~url:(link ~token:(Challenge.token_to_string pr.token))

(* Passwordless: issue a one-time CODE bound to [email], deliver it via the [login_code] template, and
   return the challenge token to pair with the code at login. Always issues (any email — passwordless
   permits signup), so it is naturally non-enumerating. TTL defaults to 10 min — the right window for a
   login code (unlike reset/enrollment links). *)
let send_login_token_email t ?(ttl = 600.) email =
  match Email.normalize email with
  | Error e -> Error (string_of_error (email_error e))
  | Ok address -> (
    let svc = email_service t () in
    match Email.issue_otp svc ~ttl (Email.binding address) with
    | Error e -> Error (string_of_error (email_error e))
    | Ok issued ->
      Result.map
        (fun () -> Challenge.token_to_string issued.Email.token)
        (deliver t (fun tp -> tp.Mailer.login_code) ~email:(Email.address_to_string address) ~url:issued.Email.code))

let send_enrollment_email t ?(link = default_link "/enroll-account") uid =
  match issue_enrollment t ~ttl:t.config.enroll_token_lifetime uid with
  | Error e -> Error (string_of_error e)
  | Ok en -> (
    match primary_email en.user with
    | None -> Error "Accounts: user has no email address for enrollment"
    | Some email ->
      deliver t (fun tp -> tp.Mailer.enroll_account) ~email ~url:(link ~token:(Challenge.token_to_string en.token)))

let enroll_account_user t token ~password =
  match t.password_hasher with
  | None -> Error Password_not_configured
  | Some hasher ->
    let ( let* ) = Result.bind in
    let challenges = challenge_service t () in
    let* () = validate_password_for t challenges ~purpose:Challenge.Recovery token password in
    let* uid, record = consume_enrollment challenges token in
    let* user = find_required_user t uid in
    let* () = still_reaches record user in
    (* for the first password, and for no other: such a link is good for a month *)
    let* () =
      match set_password_by_link t record user ~was:None (hasher.hash ~password) with
      | Error Invalid_password -> Error (Login_rejected "User already has a password")
      | other -> other
    in
    let* user = find_required_user t uid in
    ensure_password_identity t user;
    (* enrollment sets the first password: terminate any pre-existing session *)
    revoke_all_sessions t uid;
    record_audit ~target_user_id:uid ~mechanism:Audit.Password t (Audit.Custom "enrollment") (Audit.User uid) Audit.Success;
    Ok user
