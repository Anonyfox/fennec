(* Where accounts are kept: in memory, or in the collections of any database that Fennec reaches (in memory, embedded or a mongod, chosen
   once by the address of it). The engine is given one and knows no more of it. *)

open Accounts_types
open Accounts_secrets
open Accounts_user
module Collection_store = Accounts_collection_store

let memory_user_store () =
  let users : (user_id, user) Hashtbl.t = Hashtbl.create 64 in
  let passwords : (user_id, string) Hashtbl.t = Hashtbl.create 64 in
  let m = Mutex.create () in
  let locked f = Mutex.lock m; Fun.protect ~finally:(fun () -> Mutex.unlock m) f in
  let find_unlocked (pred : user -> bool) = Hashtbl.to_seq_values users |> Seq.find pred in
  let find pred = locked (fun () -> find_unlocked pred) in
  let user_has_email email (u : user) =
    List.exists (fun e -> normalize_email e.address = email) u.emails
  in
  let user_has_username username (u : user) =
    option_exists (fun n -> normalize_username n = username) u.username
  in
  let find_user_by_id id = locked (fun () -> Ok (Hashtbl.find_opt users id)) in
  let find_user_by_email email =
    let email = normalize_email email in
    Ok (find (user_has_email email))
  in
  let find_user_by_username username =
    let username = normalize_username username in
    Ok (find (user_has_username username))
  in
  let exists_email_unlocked email =
    match find_unlocked (user_has_email (normalize_email email)) with Some _ -> true | None -> false
  in
  let exists_username_unlocked username =
    match find_unlocked (user_has_username (normalize_username username)) with Some _ -> true | None -> false
  in
  let exists_other_email_unlocked id email =
    match find_unlocked (fun u -> u.id <> id && user_has_email (normalize_email email) u) with Some _ -> true | None -> false
  in
  let exists_other_username_unlocked id username =
    match find_unlocked (fun u -> u.id <> id && user_has_username (normalize_username username) u) with
    | Some _ -> true
    | None -> false
  in
  let find_user_by_service ~strategy ~service_id =
    Ok
      (find (fun u ->
           match List.assoc_opt strategy u.services with
           | Some svc -> doc_get_string svc "id" = Some service_id
           | None -> false))
  in
  let create_user u ~password_hash =
    locked (fun () ->
        match validate_user_shape u with
        | Error _ as e -> e
        | Ok () ->
          if Hashtbl.mem users u.id then Error (Store_error ("duplicate user id: " ^ u.id))
          else
          match
            List.find_map
              (fun e ->
                let email = normalize_email e.address in
                if exists_email_unlocked email then Some (Duplicate_email email) else None)
              u.emails
          with
          | Some e -> Error e
          | None -> (
            match u.username with
            | Some username when exists_username_unlocked username ->
              Error (Duplicate_username (normalize_username username))
            | _ ->
              Hashtbl.add users u.id u;
              Option.iter (Hashtbl.replace passwords u.id) password_hash;
              Ok u))
  in
  let update_user id change =
    locked (fun () ->
        Result.bind (Result.bind (Option.to_result ~none:User_not_found (Hashtbl.find_opt users id)) change) @@ fun u ->
        match validate_user_shape u with
        | Error _ as e -> e
        | Ok () -> (
          match
            List.find_map
              (fun e ->
                let email = normalize_email e.address in
                if exists_other_email_unlocked u.id email then Some (Duplicate_email email) else None)
              u.emails
          with
          | Some e -> Error e
          | None -> (
            match u.username with
            | Some username when exists_other_username_unlocked u.id username ->
              Error (Duplicate_username (normalize_username username))
            | _ ->
              let updated = { u with id; updated_at = now () } in
              Hashtbl.replace users id updated;
              Ok updated)))
  in
  let password_hash id = locked (fun () -> Ok (Hashtbl.find_opt passwords id)) in
  let renew_password_hash id ~was hash =
    locked (fun () ->
        if Hashtbl.find_opt passwords id = Some was then Hashtbl.replace passwords id hash;
        Ok ())
  in
  let set_password_hash_and_bump id ?was hash =
    locked (fun () ->
        match Hashtbl.find_opt users id with
        | None -> Error User_not_found
        | Some _ when Option.fold was ~none:false ~some:(( <> ) (Hashtbl.find_opt passwords id)) -> Error Invalid_password
        | Some u ->
          let epoch = u.auth_epoch + 1 in
          (match hash with Some hash -> Hashtbl.replace passwords id hash | None -> Hashtbl.remove passwords id);
          Hashtbl.replace users id { u with auth_epoch = epoch; updated_at = now () };
          Ok epoch)
  in
  let bump_auth_epoch id =
    locked (fun () ->
        match Hashtbl.find_opt users id with
        | None -> Error User_not_found
        | Some u ->
          let epoch = u.auth_epoch + 1 in
          Hashtbl.replace users id { u with auth_epoch = epoch; updated_at = now () };
          Ok epoch)
  in
  { find_user_by_id; find_user_by_email; find_user_by_username; find_user_by_service; create_user; update_user; password_hash; renew_password_hash; set_password_hash_and_bump; bump_auth_epoch }

(* In-process login-token store for the memory backend: the session of each hashed token. Mirrors {!memory_user_store}; cannot fail. *)
let memory_token_store () : token_store =
  let rows : (string, session_info) Hashtbl.t = Hashtbl.create 64 in
  let m = Mutex.create () in
  let locked f = Mutex.lock m; Fun.protect ~finally:(fun () -> Mutex.unlock m) f in
  let update hashed change =
    locked (fun () ->
        let row = Hashtbl.find_opt rows hashed in
        Option.iter (fun info -> Hashtbl.replace rows hashed (change info)) row;
        Ok (Option.is_some row))
  in
  let delete goes =
    locked (fun () ->
        let before = Hashtbl.length rows in
        Hashtbl.filter_map_inplace (fun _ info -> if goes info then None else Some info) rows;
        Ok (before - Hashtbl.length rows))
  in
  let record s ~hashed = locked (fun () -> Hashtbl.replace rows hashed s; Ok ()) in
  let find_live ~sid ~hashed ~now =
    let is_live (i : session_info) = i.session_id = sid && i.expires_at > now in
    locked (fun () -> Ok (Option.bind (Hashtbl.find_opt rows hashed) (fun i -> if is_live i then Some i else None)))
  in
  let list_for_user user_id ~now =
    let is_theirs (i : session_info) = i.user_id = user_id && i.expires_at > now in
    locked (fun () -> Ok (List.filter is_theirs (List.of_seq (Hashtbl.to_seq_values rows))))
  in
  let touch ~hashed ~now = Result.map ignore (update hashed (fun i -> { i with last_active_at = now })) in
  let shorten ~hashed ~until = update hashed (fun i -> { i with expires_at = Float.min until i.expires_at }) in
  let revoke ~sid = Result.map (fun n -> n > 0) (delete (fun i -> i.session_id = sid)) in
  let revoke_user user_id ?keep () = delete (fun i -> i.user_id = user_id && Some i.session_id <> keep) in
  let keep ~sid ~epoch =
    let one (i : session_info) = if i.session_id = sid then { i with kept_epoch = Some epoch } else i in
    locked (fun () -> Ok (Hashtbl.filter_map_inplace (fun _ info -> Some (one info)) rows))
  in
  let gc_expired ~now = delete (fun i -> i.expires_at <= now) in
  { record; find_live; list_for_user; touch; shorten; revoke; revoke_user; keep; gc_expired }

let memory_store () =
  {
    users = memory_user_store ();
    tokens = memory_token_store ();
    identities = Identity.memory_store ();
    challenges = Challenge.memory_store ();
    passkeys = Passkey.memory_store ();
    orgs = Org.memory_store ();
    mfa = Mfa.memory_store ();
    scim = Scim.memory_store ();
    audit = Audit.memory_store ();
    ensure_indexes = (fun () -> ());
  }

module Store = struct
  type t = store
  type user = user_store

  let unavailable message =
    let store_error = Store_error message in
    let error = Error store_error in
    let string_error = Error message in
    let challenge_error = Error (Challenge.Store_error message) in
    let scim_error = Error (Scim.Store_error message) in
    let users =
      {
        find_user_by_id = (fun _ -> error);
        find_user_by_email = (fun _ -> error);
        find_user_by_username = (fun _ -> error);
        find_user_by_service = (fun ~strategy:_ ~service_id:_ -> error);
        create_user = (fun _ ~password_hash:_ -> error);
        update_user = (fun _ _ -> error);
        password_hash = (fun _ -> error);
        renew_password_hash = (fun _ ~was:_ _ -> error);
        set_password_hash_and_bump = (fun _ ?was:_ _ -> error);
        bump_auth_epoch = (fun _ -> error);
      }
    in
    let tokens =
      {
        record = (fun _ ~hashed:_ -> error);
        find_live = (fun ~sid:_ ~hashed:_ ~now:_ -> error);
        list_for_user = (fun _ ~now:_ -> error);
        touch = (fun ~hashed:_ ~now:_ -> error);
        shorten = (fun ~hashed:_ ~until:_ -> error);
        revoke = (fun ~sid:_ -> error);
        revoke_user = (fun _ ?keep:_ () -> error);
        keep = (fun ~sid:_ ~epoch:_ -> error);
        gc_expired = (fun ~now:_ -> error);
      }
    in
    let identities =
      let conflict ?verified_at ~created_at ~user_id key =
        Identity.Conflict (Identity.link ?verified_at ~user_id key ~created_at)
      in
      {
        Identity.find = (fun _ -> None);
        list = (fun ?user_id:_ () -> []);
        attach = conflict;
        detach = (fun ?allow_last:_ ~user_id:_ _ -> Identity.Link_not_found);
        merge = (fun ~from_user_id:_ ~into_user_id:_ -> Ok { Identity.from_user_id = ""; into_user_id = ""; move = []; keep = []; conflicts = [] });
      }
    in
    let challenges =
      {
        Challenge.insert = (fun _ ~secret_hash:_ -> challenge_error);
        find = (fun _ -> challenge_error);
        consume = (fun _ _ ~secret_hash:_ ~now:_ -> challenge_error);
        revoke = (fun _ ~now:_ -> challenge_error);
        revoke_user = (fun ?purpose:_ _ ~now:_ -> challenge_error);
        revoke_email = (fun ?purpose:_ _ ~now:_ -> challenge_error);
        gc_expired = (fun ~now:_ -> challenge_error);
      }
    in
    let passkeys =
      {
        Passkey.find = (fun _ -> None);
        list = (fun ?user_id:_ () -> []);
        insert = (fun _ -> string_error);
        update = (fun _ _ -> string_error);
        delete = (fun _ -> string_error);
      }
    in
    let orgs =
      {
        Org.find_org = (fun _ -> None);
        list_orgs = (fun () -> []);
        upsert_org = (fun _ -> string_error);
        delete_org = (fun _ -> string_error);
        find_membership = (fun ~org_id:_ ~user_id:_ -> None);
        list_memberships = (fun ?org_id:_ ?user_id:_ () -> []);
        upsert_membership = (fun _ -> string_error);
        update_membership = (fun ~org_id:_ ~user_id:_ _ -> string_error);
        delete_membership = (fun ~org_id:_ ~user_id:_ -> string_error);
        find_invite = (fun _ -> None);
        find_invite_by_token_hash = (fun _ -> None);
        list_invites = (fun ?org_id:_ ?email:_ () -> []);
        upsert_invite = (fun _ -> string_error);
        update_invite = (fun _ _ -> string_error);
        delete_invite = (fun _ -> string_error);
      }
    in
    let mfa =
      {
        Mfa.find = (fun _ -> None);
        list = (fun ?user_id:_ ?factor:_ () -> []);
        upsert = (fun _ -> string_error);
        replace_if_current = (fun ~current:_ _ -> string_error);
        delete = (fun _ -> string_error);
      }
    in
    let scim =
      {
        Scim.find_connection = (fun _ -> None);
        list_connections = (fun ?org_id:_ () -> []);
        upsert_connection = (fun _ -> string_error);
        delete_connection = (fun _ -> string_error);
        find_user = (fun ~connection_id:_ ~external_id:_ -> None);
        list_users = (fun ?connection_id:_ () -> []);
        change_user = (fun ~connection_id:_ ~external_id:_ _ -> scim_error);
        delete_user = (fun ~connection_id:_ ~external_id:_ -> string_error);
        find_group = (fun ~connection_id:_ ~external_id:_ -> None);
        list_groups = (fun ?connection_id:_ () -> []);
        change_group = (fun ~connection_id:_ ~external_id:_ _ -> scim_error);
        delete_group = (fun ~connection_id:_ ~external_id:_ -> string_error);
      }
    in
    let audit =
      Audit.store ~append:(fun _ -> string_error)
        ~list:(fun ~target_user_id:_ ~org_id:_ ~kind:_ -> [])
    in
    { users; tokens; identities; challenges; passkeys; orgs; mfa; scim; audit; ensure_indexes = (fun () -> ()) }

  (* ONE collection adapter over the runtime-selected backend (minimongo / embedded Burrow / native
     mongod — all behind {!Fennec_data}): the accounts store speaks this 5-op
     {!Collection_store.t}, and the backend choice (MONGO_URL) is invisible above here. *)
  let backend_collection (c : Backend_dyn.collection) : Collection_store.collection =
    let q selector = Backend_seam.query ~selector () in
    {
      Collection_store.find_one = (fun filter -> Backend_dyn.find_one c (q filter));
      find = (fun filter -> Backend_dyn.find c (q filter));
      insert_one = (fun doc -> try ignore (Backend_dyn.insert c doc); Ok () with exn -> Error (Printexc.to_string exn));
      update_one =
        (fun ~filter ~update ->
          try Ok (Backend_dyn.update c ~multi:false ~upsert:false filter update)
          with exn -> Error (Printexc.to_string exn));
      delete_many = (fun filter -> try Ok (Backend_dyn.remove c filter) with exn -> Error (Printexc.to_string exn));
    }

  let memory = memory_store

  (* The unified accounts store over ANY backend. [open_collection] yields a raw {!Backend_dyn} collection
     by name (the ambient [Dynamic.collection] at boot, or a test maker); each is wrapped for CRUD and the
     raw handle is kept for index DDL. usernameLower and emailsLower (the lowercased shadow fields) are
     UNIQUE + SPARSE, so absent usernames / email-less users never collide while present values stay unique
     — case-insensitively, on every backend (minimongo, Burrow, mongod). There is no per-flavor branch: the
     engine is chosen once, by MONGO_URL, inside {!Fennec_data}. *)
  let backend ?(prefix = "accounts") ~open_collection () =
    let name suffix = prefix ^ "_" ^ suffix in
    let users_c = open_collection (name "users") in
    let tokens_c = open_collection (name "tokens") in
    let identities_c = open_collection (name "identities") in
    let challenges_c = open_collection (name "challenges") in
    let passkeys_c = open_collection (name "passkeys") in
    let orgs_c = open_collection (name "orgs") in
    let org_memberships_c = open_collection (name "org_memberships") in
    let org_invites_c = open_collection (name "org_invites") in
    let mfa_enrollments_c = open_collection (name "mfa_enrollments") in
    let scim_connections_c = open_collection (name "scim_connections") in
    let scim_users_c = open_collection (name "scim_users") in
    let scim_groups_c = open_collection (name "scim_groups") in
    let audit_c = open_collection (name "audit") in
    let ensure_indexes () =
      let idx c ~iname ~keys ?(unique = false) ?(sparse = false) () =
        Backend_dyn.ensure_index c ~name:iname ~keys ~unique ~sparse
      in
      let k1 f = Bson.doc [ (f, Bson.int 1) ] in
      (* Index the LOWERCASED shadow fields, not display [username] / nested [emails.address]: this gives
         case-insensitive uniqueness, and these top-level keys actually populate the index on minimongo and
         burrow (a dotted [emails.address] extracts no key there, so the old definition was a silent no-op
         off mongod and uniqueness rested entirely on the app-level check). Fresh index names so a re-run
         against a persistent mongod that still has the old indexes can't hit an options conflict. *)
      idx users_c ~iname:"uniq_username_lower" ~keys:(k1 "usernameLower") ~unique:true ~sparse:true ();
      idx users_c ~iname:"uniq_email_lower" ~keys:(k1 "emailsLower") ~unique:true ~sparse:true ();
      idx tokens_c ~iname:"by_user" ~keys:(k1 "userId") ();
      idx tokens_c ~iname:"by_session" ~keys:(k1 "sid") ();
      idx tokens_c ~iname:"by_expiry" ~keys:(k1 "expiresAt") ();
      idx identities_c ~iname:"by_user" ~keys:(k1 "userId") ();
      idx identities_c ~iname:"by_stable_key" ~keys:(k1 "stableKey") ();
      idx challenges_c ~iname:"by_expiry" ~keys:(k1 "expiresAt") ();
      idx challenges_c ~iname:"by_user" ~keys:(k1 "metadata.userId") ();
      idx challenges_c ~iname:"by_email" ~keys:(k1 "metadata.email") ();
      idx passkeys_c ~iname:"by_user" ~keys:(k1 "userId") ();
      idx orgs_c ~iname:"by_domain" ~keys:(k1 "domains.name") ();
      idx org_memberships_c ~iname:"by_org" ~keys:(k1 "orgId") ();
      idx org_memberships_c ~iname:"by_user" ~keys:(k1 "userId") ();
      idx org_invites_c ~iname:"by_org" ~keys:(k1 "orgId") ();
      idx org_invites_c ~iname:"by_email" ~keys:(k1 "email") ();
      idx org_invites_c ~iname:"by_token" ~keys:(k1 "tokenHash") ~unique:true ();
      idx org_invites_c ~iname:"by_expiry" ~keys:(k1 "expiresAt") ();
      idx mfa_enrollments_c ~iname:"by_user" ~keys:(k1 "userId") ();
      idx scim_connections_c ~iname:"by_org" ~keys:(k1 "orgId") ();
      idx scim_users_c ~iname:"by_connection" ~keys:(k1 "connectionId") ();
      idx scim_groups_c ~iname:"by_connection" ~keys:(k1 "connectionId") ();
      idx audit_c ~iname:"by_target_user" ~keys:(k1 "targetUserId") ();
      idx audit_c ~iname:"by_org" ~keys:(k1 "orgId") ();
      idx audit_c ~iname:"by_kind" ~keys:(k1 "kind") ();
      idx audit_c ~iname:"by_time" ~keys:(Bson.doc [ ("at", Bson.int (-1)) ]) ()
    in
    Collection_store.make ~ensure_indexes
      {
        users = backend_collection users_c;
        tokens = backend_collection tokens_c;
        identities = backend_collection identities_c;
        challenges = backend_collection challenges_c;
        passkeys = backend_collection passkeys_c;
        orgs = backend_collection orgs_c;
        org_memberships = backend_collection org_memberships_c;
        org_invites = backend_collection org_invites_c;
        mfa_enrollments = backend_collection mfa_enrollments_c;
        scim_connections = backend_collection scim_connections_c;
        scim_users = backend_collection scim_users_c;
        scim_groups = backend_collection scim_groups_c;
        audit = backend_collection audit_c;
      }

  (* The in-process minimongo store: a fresh Minimongo per collection, needing no Eio switch — [backend]
     with a memory maker. It is the BSON-accurate reference backend for the inline tests (the same codecs
     as Burrow / native mongod); the framework reaches the engines by MONGO_URL via {!native_store}. *)
  let minimongo () = backend ~open_collection:(fun _ -> Backend_dyn.in_memory ()) ()

  (* annotate [t : store]: the umbrella {!Accounts_types.config} now also carries [orgs]/[passkeys]
     labels, so the projections below must be pinned to the [store] record (the last-defined wins
     otherwise). *)
  let users (t : store) = t.users
  let tokens (t : store) = t.tokens
  let identities (t : store) = t.identities
  let challenges (t : store) = t.challenges
  let passkeys (t : store) = t.passkeys
  let orgs (t : store) = t.orgs
  let mfa (t : store) = t.mfa
  let scim (t : store) = t.scim
  let audit (t : store) = t.audit
  let ensure_indexes (t : store) = t.ensure_indexes ()
end

let%test "Store.minimongo challenge facet is single-use" =
  let store = Store.minimongo () in
  let challenges =
    Challenge.make ~secret:"accounts-challenge-secret" ~store:(Store.challenges store) ~ttl:60. ()
  in
  match Challenge.create challenges ~purpose:Challenge.Email_login () with
  | Error _ -> false
  | Ok issued ->
    Result.is_ok (Challenge.consume challenges ~purpose:Challenge.Email_login issued.token)
    && Challenge.consume challenges ~purpose:Challenge.Email_login issued.token = Error Challenge.Already_consumed

let%test "Store.minimongo audit facet appends and filters events" =
  let store = Store.minimongo () in
  let audit = Store.audit store in
  let a = Audit.event ~id:"evt-1" ~at:1. ~target_user_id:"u1" ~org_id:"org" Audit.Login Audit.Anonymous Audit.Success in
  let b = Audit.event ~id:"evt-2" ~at:2. ~target_user_id:"u2" ~org_id:"org" Audit.Logout Audit.Anonymous Audit.Success in
  Audit.append audit a = Ok ()
  && Audit.append audit b = Ok ()
  && Result.is_error (Audit.append audit a)
  && Audit.list ~target_user_id:"u1" audit = [ a ]
  && Audit.list ~org_id:"org" audit = [ a; b ]
  && Audit.list ~kind:Audit.Logout audit = [ b ]

let%test "Store.minimongo org facet persists org membership and invite documents" =
  let store = Store.minimongo () in
  let orgs = Store.orgs store in
  let domain = match Org.domain ~verified:true "example.com" with Ok d -> d | Error _ -> assert false in
  let org = match Org.org ~id:"acme" ~name:"Acme" ~domains:[ domain ] () with Ok o -> o | Error _ -> assert false in
  let membership =
    match Org.membership ~now:(fun () -> 10.) ~org_id:"acme" ~user_id:"u1" ~role:"admin" () with
    | Ok membership -> membership
    | Error _ -> assert false
  in
  let invite =
    match
      Org.invite ~now:(fun () -> 20.) ~id:"inv1" ~org_id:"acme" ~email:"Ada@Example.com" ~role:"member"
        ~token_hash:"hash" ()
    with
    | Ok invite -> invite
    | Error _ -> assert false
  in
  orgs.upsert_org org = Ok ()
  && orgs.upsert_membership membership = Ok ()
  && orgs.upsert_invite invite = Ok ()
  && orgs.find_org "acme" = Some org
  && orgs.find_membership ~org_id:"acme" ~user_id:"u1" = Some membership
  && orgs.list_invites ~email:"ada@example.com" () = [ invite ]

let%test "Store.minimongo mfa facet persists enrollments" =
  let store = Store.minimongo () in
  let mfa = Store.mfa store in
  let enrollment =
    match
      Mfa.enrollment ~now:(fun () -> 10.) ~status:Mfa.Active ~id:"mfa1" ~user_id:"u1" ~factor:Mfa.Totp
        ~secret:"SECRET" ~last_step:1L ~confirmed_at:11. ()
    with
    | Ok enrollment -> enrollment
    | Error _ -> assert false
  in
  let next = { enrollment with Mfa.last_step = Some 2L } in
  let stale = { enrollment with Mfa.last_step = Some 3L } in
  mfa.upsert enrollment = Ok ()
  && mfa.find "mfa1" = Some enrollment
  && mfa.replace_if_current ~current:enrollment next = Ok true
  && mfa.replace_if_current ~current:enrollment stale = Ok false
  && mfa.find "mfa1" = Some next
  && mfa.list ~user_id:"u1" ~factor:Mfa.Totp () = [ next ]

let%test "Store.minimongo scim facet persists connection users and groups" =
  let store = Store.minimongo () in
  let scim = Store.scim store in
  let connection =
    match Scim.connection ~id:"corp" ~org_id:"acme" ~bearer_token:"very-secret-scim-token" () with
    | Ok connection -> connection
    | Error _ -> assert false
  in
  let user =
    match Scim.user ~external_id:"u1" ~user_name:"ada" ~emails:[ "Ada@example.com" ] () with
    | Ok user -> user
    | Error _ -> assert false
  in
  let group =
    match Scim.group ~external_id:"g1" ~display_name:"Admins" ~members:[ "u1" ] () with
    | Ok group -> group
    | Error _ -> assert false
  in
  scim.upsert_connection connection = Ok ()
  && scim.change_user ~connection_id:connection.id ~external_id:"u1" (fun was -> if was = None then Ok user else Error Unknown_resource) = Ok user
  && scim.change_group ~connection_id:connection.id ~external_id:"g1" (fun _ -> Ok group) = Ok group
  && scim.change_user ~connection_id:connection.id ~external_id:"u2" (fun was -> Option.to_result ~none:Scim.Unknown_resource was)
     = Error Scim.Unknown_resource
  && scim.find_connection "corp" = Some connection
  && scim.find_user ~connection_id:"corp" ~external_id:"u1" = Some user
  && scim.find_group ~connection_id:"corp" ~external_id:"g1" = Some group
