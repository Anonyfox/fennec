(* accounts_integration_test.ml — the engine-integration + HTTP/DDP-system test suite.

   These [let%test] blocks exercise the Accounts ENGINE end-to-end (create/login/session/MFA/
   lifecycle/identity-link/role/org) and its HTTP surface (the *_paw routes, SCIM provisioning,
   OAuth/OIDC/SAML callbacks, the session paw). They build on the shared in-memory fixture —
   [test_accounts], [Store.minimongo], [memory_store], [test_active_totp], the [req_]/[post_form_]/…
   HTTP helpers — which lives in {!Accounts_native}. That fixture sits ABOVE the whole engine (it
   needs [make] plus an assembled store from {!Accounts_collection_store}), so it cannot be pushed
   down into the engine leaves (accounts_login.ml / accounts_lifecycle.ml / …) without inverting the
   dependency. Per the house rule, integration tests are the one case where a dedicated file is
   correct: they are grouped here, riding on that fixture, rather than force-split across the engine
   modules they happen to touch.

   The HTTP session-view serializers ([session_doc] / [session_paw]) live in {!Accounts_session},
   opened here so the two tests covering them see the transparent engine [t]. *)

open Accounts_base
open Accounts_native
open Accounts_session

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


let%test "password_hasher verifies matching passwords and rejects wrong ones" =
  let h = password_hasher ~iterations:2 () in
  let hash = h.hash ~password:"pw" in
  h.verify ~password:"pw" ~hash && not (h.verify ~password:"bad" ~hash)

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
  let store = memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store () in
  match create_user a ~username:"ada" ~password:"pw" () with
  | Error Password_not_configured -> store.users.find_user_by_username "ada" = Ok None
  | _ -> false

let%test "create_user passes the initial password hash to the store atomically" =
  let backing = memory_store () in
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
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:test_hasher () in
  match create_user a ~username:"ada" ~password:"pw" () with
  | Ok _ -> !password_hash_seen = Some "test$pw"
  | Error _ -> false

let%test "a refused create_user never stretches the password (the idempotent re-seed costs nothing)" =
  let stretched = ref 0 in
  let counting : Password.hasher =
    { test_hasher with hash = (fun ~password -> incr stretched; test_hasher.hash ~password) }
  in
  let a = make ~secret:"accounts-test-secret" ~store:(memory_store ()) ~password_hasher:counting () in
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

let%test "login_with_password issues a verifiable token" =
  let a = test_accounts () in
  match create_user a ~username:"ada" ~password:"pw" () with
  | Error _ -> false
  | Ok u -> (
    match login_with_password a (By_username "ada") ~password:"pw" with
    | Ok (_, token) -> verify_token a token = Ok u.id
    | Error _ -> false)

let%test "login_with_password_completion branches before issuing a token when MFA is active" =
  let store = memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:test_hasher () in
  match create_user a ~username:"ada" ~password:"pw" () with
  | Error _ -> false
  | Ok u ->
    ignore (store.mfa.Mfa.upsert (test_active_totp u.id));
    (match login_with_password_completion a (By_username "ada") ~password:"pw" with
    | Ok (Step_up_required step_up) ->
      step_up.user.id = u.id
      && step_up.step_up.user_id = u.id
      && step_up.step_up.requirement.Mfa.level = Mfa.Multi_factor
    | _ -> false)
    && login_with_password a (By_username "ada") ~password:"pw"
       = Error (Login_rejected "MFA step-up required")

let%test "complete_login_step_up issues an MFA-bearing session" =
  let store = memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:test_hasher () in
  match create_user a ~username:"ada" ~password:"pw" () with
  | Error _ -> false
  | Ok u -> (
    ignore (store.mfa.Mfa.upsert (test_active_totp u.id));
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

let%test "complete_login_step_up keeps the challenge alive on wrong-user verification" =
  let store = memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:test_hasher () in
  match (create_user a ~username:"ada" ~password:"pw" (), create_user a ~username:"grace" ~password:"pw" ()) with
  | Ok ada, Ok grace -> (
    ignore (store.mfa.Mfa.upsert (test_active_totp ada.id));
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

let%test "wrong password is rejected" =
  let a = test_accounts () in
  let _ = create_user a ~username:"ada" ~password:"pw" () in
  match login_with_password a (By_username "ada") ~password:"bad" with Error Invalid_password -> true | _ -> false

let%test "set_password changes the login secret and bumps the auth epoch" =
  let store = memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:test_hasher ~validate_every_request:true () in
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

let%test "set_password uses the store's atomic hash-and-bump operation" =
  let backing = memory_store () in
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
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:test_hasher () in
  match create_user a ~username:"ada" ~password:"old" () with
  | Error _ -> false
  | Ok u -> set_password a u.id ~password:"new" = Ok () && !atomic_called

let%test "change_password requires the old password and bumps the auth epoch" =
  let store = memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:test_hasher ~validate_every_request:true () in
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

let%test "issue_password_reset is non-enumerating for missing email" =
  let a = test_accounts () in
  issue_password_reset a "missing@example.com" = Ok None

let%test "password policy applies to create change set and reset flows" =
  let store = memory_store () in
  let a =
    make ~secret:"accounts-test-secret" ~store ~password_hasher:test_hasher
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

let%test_unit "a password that the rules refuse does not use up the link" =
  let ok what = function Ok x -> x | Error e -> failwith (what ^ ": " ^ string_of_error e) in
  let policy = Password.policy ~min_length:8 () in
  let a = make ~secret:"accounts-test-secret" ~store:(memory_store ()) ~password_hasher:test_hasher ~password_policy:policy () in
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

let%test "reset_password consumes a single-use token and returns a fresh session" =
  let store = memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:test_hasher ~validate_every_request:true () in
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

let%test "reset_password_completion requires step-up when active MFA exists" =
  let store = memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:test_hasher () in
  match create_user a ~username:"ada" ~email:"ada@example.com" ~password:"old" () with
  | Error _ -> false
  | Ok u -> (
    ignore (store.mfa.Mfa.upsert (test_active_totp u.id));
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

let%test "enroll_account_completion requires step-up when active MFA exists" =
  let store = memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:test_hasher () in
  match create_user a ~username:"ada" ~email:"ada@example.com" () with
  | Error _ -> false
  | Ok u -> (
    ignore (store.mfa.Mfa.upsert (test_active_totp u.id));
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

let%test "verify_email marks the user email verified and attaches a verified identity" =
  let store = memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:test_hasher () in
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

let%test "verify_email_completion requires step-up when active MFA exists" =
  let store = memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:test_hasher () in
  match create_user a ~username:"ada" ~email:"ADA@example.com" ~password:"pw" () with
  | Error _ -> false
  | Ok u -> (
    ignore (store.mfa.Mfa.upsert (test_active_totp u.id));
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

let%test "issue_email_verification rejects an address outside the user record" =
  let a = test_accounts () in
  match create_user a ~username:"ada" ~email:"ada@example.com" ~password:"pw" () with
  | Error _ -> false
  | Ok u ->
    issue_email_verification a u.id "other@example.com" = Error (Invalid_user "Email is not on this user")

let%test "email mutation helpers normalize link and protect usable credentials" =
  let store = memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:test_hasher () in
  match create_user a ~username:"ada" ~password:"pw" () with
  | Error _ -> false
  | Ok u ->
    let old_key = test_verified_email_key "ada@example.com" in
    let new_key = test_verified_email_key "ada2@example.com" in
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

let%test "email mutation rejects removing the last usable credential" =
  let store = memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:test_hasher () in
  match create_user a ~username:"ada" ~email:"ada@example.com" () with
  | Error _ -> false
  | Ok u -> (
    match issue_email_verification a u.id "ada@example.com" with
    | Error _ -> false
    | Ok issued -> (
      match verify_email a issued.token with
      | Error _ -> false
      | Ok _ -> remove_email a u.id "ada@example.com" = Error (Login_rejected "Cannot remove the last usable credential")))

let%test "verified email attach rolls back when the user update fails" =
  let backing = memory_store () in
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
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:test_hasher () in
  match create_user a ~username:"ada" ~password:"pw" () with
  | Error _ -> false
  | Ok u ->
    fail_update := true;
    let key = test_verified_email_key "ada@example.com" in
    add_email a ~verified:true u.id "ada@example.com" = Error (Store_error "forced update failure")
    && Option.is_none (store.identities.Identity.find key)
    &&
    match backing.users.find_user_by_id u.id with
    | Ok (Some stored) -> stored.emails = []
    | _ -> false

let%test "verified email detach rolls back when the user update fails" =
  let backing = memory_store () in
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
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:test_hasher () in
  match create_user a ~username:"ada" ~email:"ada@example.com" ~password:"pw" () with
  | Error _ -> false
  | Ok u -> (
    match issue_email_verification a u.id "ada@example.com" with
    | Error _ -> false
    | Ok issued -> (
      match verify_email a issued.token with
      | Error _ -> false
      | Ok _ ->
        let key = test_verified_email_key "ada@example.com" in
        fail_update := true;
        remove_email a u.id "ada@example.com" = Error (Store_error "forced update failure")
        &&
        match store.identities.Identity.find key with
        | Some link -> link.user_id = u.id
        | None -> false))

let%test "password users get a password identity link" =
  let a = test_accounts () in
  match create_user a ~username:"ada" ~password:"pw" () with
  | Error _ -> false
  | Ok u -> (
    match linked_identities a u.id with
    | Error _ -> false
    | Ok links -> List.exists (fun (link : Identity.link) -> Identity.kind link.key = Identity.Password) links)

let%test "unlink_identity rejects the last usable credential" =
  let store = memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:test_hasher () in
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

let%test "unlink_identity allows removing one of several usable credentials and bumps epoch" =
  let store = memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:test_hasher ~validate_every_request:true () in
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

(* a passkey of somebody, and what the device answers that has it when it is asked *)
let device_ ?id user_id =
  let credential = test_passkey_credential ?id user_id in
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
  let rp = passkey_rp_ () and ok = Result.get_ok in
  let account kind store =
    let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:test_hasher () in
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
  account "in memory" (memory_store ());
  account "in a database" (Store.minimongo ())

let%test "merge_identities moves source links and revokes both users" =
  let store = memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:test_hasher ~validate_every_request:true () in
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
  let store = memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:test_hasher ~validate_every_request:false () in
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
      Result.is_ok ((Store.users store).bump_auth_epoch u.id)
      && verify_token a token = Ok u.id
      && login_with_token a token = Error Invalid_token)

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
let cookie_user_id_ a token =
  let c = paw a () (Conn.make (req_ ~headers:[ ("Cookie", a.cookie ^ "=" ^ token) ] "/")) in
  user_id c

let%test "reset_password prunes the session rows: verify_token + list_sessions die (zero-read leak closed)" =
  let store = memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:test_hasher ~validate_every_request:false () in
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
  let store = memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:test_hasher ~validate_every_request:false () in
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
  let store = memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:test_hasher ~validate_every_request:false () in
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
  let store = memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:test_hasher ~validate_every_request:false () in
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
  let store = memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:test_hasher ~validate_every_request:false () in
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

let%test "reset_password also kills the cookie paw path end-to-end (validate_every_request=true)" =
  (* the cookie path only consults the store when validate_every_request is on; there the pruned row +
     bumped epoch make a reset session anonymous through [paw], closing the full stack (not just the
     bearer path). *)
  let store = memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:test_hasher ~validate_every_request:true () in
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

let%test "list_sessions returns one entry per live session with configurable-expiry metadata" =
  let store = memory_store () in
  let lifetime = 3600. in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:test_hasher ~lifetime () in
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

let%test "revoke_session removes one session, leaves the others, and bumps no epoch" =
  let store = memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:test_hasher () in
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
    let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:test_hasher () in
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
  List.iter on [ ("in memory", memory_store ()); ("in a database", Store.minimongo ()) ]

let%test "revoke_session is scoped to the owner and refuses unknown ids" =
  let store = memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:test_hasher () in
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

let%test "logout_other_clients revokes token rows so verify_token fails even on the zero-read path" =
  let store = memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:test_hasher ~validate_every_request:false () in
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
  let store = memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:test_hasher ~lifetime:3600. () in
  match create_user a ~username:"ada" ~password:"pw" () with
  | Error _ -> false
  | Ok u -> (
    match login_with_password a (By_username "ada") ~password:"pw" with
    | Ok _ -> (
      let tokens = Store.tokens store in
      let future = now () +. 7200. (* past the 3600s lifetime *) in
      match (list_sessions a u.id, tokens.list_for_user u.id ~now:future) with
      | Ok [ _ ], Ok [] -> (
        (* a future-dated gc prunes the one expired row; a second pass finds nothing *)
        match tokens.gc_expired ~now:future with
        | Ok 1 -> ( match tokens.gc_expired ~now:future with Ok 0 -> true | _ -> false)
        | _ -> false)
      | _ -> false)
    | Error _ -> false)

let%test "non-active users cannot start or keep validated sessions" =
  let store = memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:test_hasher ~validate_every_request:true () in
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

let%test "logout_other_clients_and_refresh invalidates old tokens and returns a usable replacement" =
  let store = memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:test_hasher ~validate_every_request:true () in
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

let%test "blank strategy names are rejected at registration" =
  let a = test_accounts () in
  match register_strategy a { name = " "; login = (fun ~credentials:_ -> Error Invalid_token) } with
  | () -> false
  | exception Invalid_argument _ -> true


let%test "login_with_identity creates a user when signup is allowed" =
  let a = test_accounts () in
  let identity_store = Identity.memory_store () in
  let key = identity_ok (Identity.oauth ~provider:"github" ~subject:"ada") in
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
  let key = identity_ok (Identity.oauth ~provider:"github" ~subject:"ada") in
  match create_user a ~username:"ada" () with
  | Error _ -> false
  | Ok user ->
    ignore (identity_store.attach ~created_at:1. ~user_id:user.id key);
    let facts = external_identity key in
    (match login_with_identity a ~identity_store ~strategy:"github" facts with
    | Ok r -> (not r.created) && r.linked = None && r.user.id = user.id && verify_token a r.token = Ok user.id
    | Error _ -> false)

let%test "login_with_identity_completion branches before issuing a token when MFA is active" =
  let store = memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:test_hasher () in
  let identity_store = Identity.memory_store () in
  let key = identity_ok (Identity.oauth ~provider:"github" ~subject:"ada") in
  match create_user a ~username:"ada" () with
  | Error _ -> false
  | Ok user ->
    ignore (store.mfa.Mfa.upsert (test_active_totp user.id));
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
  let key = identity_ok (Identity.passkey ~credential_id:"cred" ()) in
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
  let key = identity_ok (Identity.oidc ~issuer:"https://idp.example" ~connection:"main" ~subject:"sub") in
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
  let key = identity_ok (Identity.oidc ~issuer:"https://idp.example" ~connection:"main" ~subject:"sub") in
  match create_user a ~email:"ada@example.com" () with
  | Error _ -> false
  | Ok _ ->
    let facts = external_identity key ~email:"ada@example.com" in
    login_with_identity a ~identity_store ~link_verified_email:true ~strategy:"oidc" facts = Error User_not_found

let from_ provider ?email subject =
  let key = identity_ok (Identity.oauth ~provider ~subject) in
  external_identity key ?email ~email_verified:(email <> None) ~service:(provider, Bson.doc [ ("id", Bson.str subject) ])

let comes_by_ provider a address = login_with_identity a ~allow_signup:true ~link_verified_email:true ~strategy:provider (from_ provider ~email:address address)
let addresses_ (u : user) = List.map (fun e -> (e.address, e.verified)) u.emails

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
    let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:test_hasher () in
    let eve = ok (create_user a ~username:"eve" ~email:ada ~password:"eves" ()) in
    let github = from_ "github" "eve" and directory = identity_ok (Identity.scim ~org_id:"corp" ~external_id:"ada") in
    ignore (ok (link_identity a eve.id github));
    ignore (store.identities.Identity.attach ~created_at:1. ~user_id:eve.id directory);
    ignore (ok (register_passkey_credential a (test_passkey_credential eve.id)));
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
    (fun way -> List.iter (waits_until way) [ ("in memory", memory_store ()); ("in a database", Store.minimongo ()) ])
    [ ("by a provider", by_a_provider); ("by a mailed code", by_a_mailed_code); ("by a link for the password", by_a_link_for_the_password);
      ("by a link for the first password", by_a_link_for_the_first_password) ]

let%test_unit "an account with a second factor is not given away, whoever proves its address" =
  let a, account, _ = with_authenticators_ () in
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

let%test "link_identity attaches a provider to an existing user without issuing a session" =
  let store = Store.minimongo () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:test_hasher () in
  let key = identity_ok (Identity.oauth ~provider:"github" ~subject:"ada") in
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
        && (Store.identities store).find key = Some link
        && List.assoc_opt "github" stored.services = Some (Bson.doc [ ("id", Bson.str "ada") ])))

let%test "link_current_identity uses the authenticated request user, as long as the session lives" =
  let store = Store.minimongo () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:test_hasher () in
  let key = identity_ok (Identity.oauth ~provider:"github" ~subject:"ada") in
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
           ((Store.identities store).find key)
      && link_current_identity a
           (Conn.make (H.make_request ~meth:H.GET ~path:"/settings" ()))
           (external_identity key)
         = Error User_not_found
      &&
      let another = identity_ok (Identity.oauth ~provider:"github" ~subject:"eve") in
      Result.is_ok (logout_other_clients a user.id)
      && link_current_identity a c (external_identity another) = Error User_not_found)

let%test "totp helper lifecycle confirms verifies and rejects replay deterministically" =
  let store = Store.minimongo () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:test_hasher () in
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
  let base = Store.minimongo () in
  let mfa = Store.mfa base in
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
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:test_hasher () in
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
  let store = Store.minimongo () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:test_hasher () in
  match create_user a ~username:"ada" () with
  | Error _ -> false
  | Ok user -> (
    match enroll_totp a user.id with
    | Error _ -> false
    | Ok setup -> (
      match (Store.mfa store).find setup.enrollment.id with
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
          match (Store.mfa store).find setup.enrollment.id with
          | None -> false
          | Some active ->
            let tampered = { active with secret = Some (sealed ^ "x") } in
            Result.is_ok ((Store.mfa store).upsert tampered)
            && verify_totp_factor a setup.enrollment.id ~time:60.
                 ~code:(Mfa.totp_code ~time:60. setup.totp)
               = Error (Store_error "TOTP enrollment secret could not be opened"))))

let%test "backup code helper replaces hashes and consumes each code once" =
  let store = Store.minimongo () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:test_hasher () in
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
               ((Store.mfa store).find setup.enrollment.id))
      | [] -> false))

let%test "organization invite helper stores only hashes and binds acceptance to the invited email" =
  let store = Store.minimongo () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:test_hasher () in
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
      && (Store.orgs store).find_invite issued.invite.id = Some issued.invite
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
             ((Store.orgs store).find_invite issued.invite.id))
  | _ -> false

let%test "re-inviting an address replaces its pending invite: one row, only the newest link works" =
  List.for_all
    (fun store ->
      let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:test_hasher () in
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
    [ Store.memory (); Store.minimongo () ]

let%test "an invite can be revoked, and an expired one is no longer open" =
  let a = make ~secret:"accounts-test-secret" ~store:(Store.minimongo ()) ~password_hasher:test_hasher () in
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

let%test "members: list, a user's orgs, change a role, remove; deleting the org takes its members and invites" =
  let store = Store.minimongo () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:test_hasher () in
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
         (Audit.list (Store.audit store))
    && find_org a "acme" = None
    && org_members a "acme" = []
    && (Store.orgs store).list_invites ~org_id:"acme" () = []
    && orgs_of ada.id = [ "dune" ]
  | _ -> false

let%test "helper audit events never include raw invite tokens or MFA backup codes" =
  let store = Store.minimongo () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:test_hasher () in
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
        Audit.list (Store.audit store)
        |> List.concat_map (fun event -> List.map snd event.Audit.metadata)
      in
      List.for_all (fun raw -> not (List.exists (String.equal raw) metadata_values)) raw_values
    | _ -> false)
  | _ -> false

let%test "signing up then in hashes the password once, and the session is the new user's" =
  let hashes = ref 0 in
  let hasher = { test_hasher with hash = (fun ~password -> incr hashes; test_hasher.hash ~password) } in
  let a = make ~secret:"accounts-test-secret" ~store:(memory_store ()) ~password_hasher:hasher () in
  match create_user a ~email:"new@example.com" ~password:"correct horse battery" () with
  | Error _ -> false
  | Ok u -> (
    match login_new_user a u with
    | Ok (_, token) -> !hashes = 1 && verify_token a token = Ok u.id
    | Error _ -> false)

let%test "a login that fails says and costs the same, whether there is such an account, or one without a password, or none" =
  let work = ref 0 in
  let hasher =
    let hash ~password = incr work; test_hasher.hash ~password and verify ~password ~hash = incr work; test_hasher.verify ~password ~hash in
    { test_hasher with hash; verify }
  in
  let a = make ~secret:"accounts-test-secret" ~store:(memory_store ()) ~password_hasher:hasher () in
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
  List.iter on [ ("in memory", memory_store ()); ("in a database", Store.minimongo ()) ]

let%test_unit "two changes of one account at the same moment: neither undoes the other" =
  let ok what = function Ok x -> x | Error e -> failwith (what ^ ": " ^ string_of_error e) in
  let admin = Roles.Role.admin and editor = Roles.Role.v_exn "editor" in
  let on (where, here, there) =
    let accounts store = make ~secret:"accounts-test-secret" ~store ~password_hasher:test_hasher () in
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
  let memory = memory_store () and database = Store.minimongo () and here, there, _ = test_two_servers () in
  List.iter on [ ("in memory", memory, memory); ("in a database", database, database); ("two servers", here, there) ]

let%test_unit "what ends the sessions of an account also ends one that is just coming to be [budget 250ms: forty accounts]" =
  let ok what = function Ok x -> x | Error e -> failwith (what ^ ": " ^ string_of_error e) in
  let on (where, here, there) =
    let accounts ?(password_hasher = test_hasher) store = make ~secret:"accounts-test-secret" ~store ~password_hasher () in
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
      let verify ~password ~hash = let right = test_hasher.verify ~password ~hash in other (); right in
      check ("a sign-in under way, and " ^ what) (is_dead (sign_in (accounts ~password_hasher:{ test_hasher with verify } here) u));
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
      ok "second factor" (Result.map_error (fun e -> Store_error e) (here.mfa.Mfa.upsert (test_active_totp u.id)));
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
  let memory = memory_store () and database = Store.minimongo () and here, there, _ = test_two_servers () in
  List.iter on [ ("in memory", memory, memory); ("in a database", database, database); ("two servers", here, there) ]

let%test_unit "at whatever moment another server steps in: what may happen once happens once [budget 3000ms: some hundred turns]" =
  let ok what = function Ok x -> x | Error e -> failwith (what ^ ": " ^ string_of_error e) in
  let here, there, between = test_two_servers () in
  let a = make ~secret:"accounts-test-secret" ~store:here ~password_hasher:test_hasher () in
  let b = make ~secret:"accounts-test-secret" ~store:there ~password_hasher:test_hasher () in
  let count = ref 0 in
  let fresh name = incr count; name ^ string_of_int !count in
  let account () = let name = fresh "ada" in ok "create" (create_user b ~username:name ~email:(name ^ "@example.com") ~password:"old" ()) in
  (* [scenario ()] makes everything anew and gives what this server does, what the other one does, and what has to be true of both answers.
     The other one steps in after the first step of this one in the database, in the next turn after the second, and so on. *)
  let at_every_moment what scenario =
    let rec turn step =
      let this, other, right = scenario () in
      let left = ref step and answer = ref None in
      between := (fun () -> decr left; if !left = 0 then answer := Some (other ()));
      let mine = Fun.protect ~finally:(fun () -> between := ignore) this in
      match !answer with
      | None -> Hunt_unit.check (what ^ ": there is a moment to step in") (step > 1)
      | Some others ->
        Hunt_unit.check (Printf.sprintf "%s, after step %d" what step) (right (Result.is_ok mine) (Result.is_ok others));
        turn (step + 1)
    in
    turn 1
  in
  let one_of_them mine others = mine <> others in
  at_every_moment "a link for a new password" (fun () ->
      let u = account () in
      let issued = Option.get (ok "issue" (issue_password_reset b (List.hd u.emails).address)) in
      let reset t password () = reset_password t issued.token ~password in
      (reset a "mine", reset b "others", one_of_them));
  (* a password is only set in the place of the one that it was decided by: whoever comes second has to begin anew *)
  let opens (u : user) password = Result.is_ok (login_with_password b (By_id u.id) ~password) in
  let link_for (u : user) = (Option.get (ok "issue" (issue_password_reset b (List.hd u.emails).address))).token in
  at_every_moment "a stranger who changes the password while its owner sets another by a link" (fun () ->
      let u = account () in
      let token = link_for u in
      ( (fun () -> change_password a u.id ~old_password:"old" ~new_password:"stranger"),
        (fun () -> reset_password b token ~password:"owner"),
        fun changed taken_back ->
          one_of_them changed taken_back
          && (taken_back || Result.is_ok (reset_password b (link_for u) ~password:"owner"))
          && opens u "owner" && not (opens u "stranger") ));
  at_every_moment "a password that is set by a link while it is changed" (fun () ->
      let u = account () in
      let token = link_for u in
      ( (fun () -> reset_password a token ~password:"mine"),
        (fun () -> change_password b u.id ~old_password:"old" ~new_password:"others"),
        fun mine others -> one_of_them mine others && opens u (if mine then "mine" else "others") ));
  at_every_moment "two links for a new password" (fun () ->
      let u = account () in
      let first = link_for u and second = link_for u in
      ( (fun () -> reset_password a first ~password:"mine"),
        (fun () -> reset_password b second ~password:"others"),
        fun mine others -> one_of_them mine others && opens u (if mine then "mine" else "others") ));
  at_every_moment "a password that is changed twice" (fun () ->
      let u = account () in
      let change t new_password () = change_password t u.id ~old_password:"old" ~new_password in
      (change a "mine", change b "others", fun mine others -> one_of_them mine others && opens u (if mine then "mine" else "others")));
  at_every_moment "a first password that is set by two links" (fun () ->
      let name = fresh "bob" in
      let u = ok "create" (create_user b ~username:name ~email:(name ^ "@example.com") ()) in
      let link () = (ok "issue" (issue_enrollment b u.id)).token in
      let first = link () and second = link () in
      ( (fun () -> enroll_account a first ~password:"mine"),
        (fun () -> enroll_account b second ~password:"others"),
        fun mine others -> one_of_them mine others && opens u (if mine then "mine" else "others") ));
  at_every_moment "guesses at a code" (fun () ->
      let service store = Challenge.make ~secret:"accounts-test-secret" ~store () in
      let issued = Result.get_ok (Challenge.create (service there.challenges) ~purpose:Challenge.Email_login ~max_attempts:3 ()) in
      let wrong = Challenge.token_of_string (issued.record.id ^ ".wrong") in
      let guess store () = Challenge.consume (service store) ~purpose:Challenge.Email_login wrong in
      let attempts () = match there.challenges.find issued.record.id with Ok (Some r) -> r.attempts | _ -> -1 in
      (guess here.challenges, guess there.challenges, fun _ _ -> attempts () = 2));
  at_every_moment "a link that is used while it is taken back" (fun () ->
      let service store = Challenge.make ~secret:"accounts-test-secret" ~store () in
      let issued = Result.get_ok (Challenge.create (service there.challenges) ~purpose:Challenge.Email_login ()) in
      let revoke () = match Challenge.revoke (service there.challenges) issued.record.id with Ok true -> Ok () | _ -> Error () in
      ((fun () -> Result.map_error ignore (Challenge.consume (service here.challenges) ~purpose:Challenge.Email_login issued.token)), revoke, one_of_them));
  let org () = let id = fresh "org" in ignore (ok "org" (create_org b ~id ~name:id ())); id in
  let is_member org_id (u : user) = org_membership b ~org_id u.id <> None in
  let invited () =
    let u = account () and org_id = org () in
    let issued = ok "invite" (issue_org_invite b ~org_id ~email:(List.hd u.emails).address ~role:"viewer" ()) in
    (u, org_id, issued)
  in
  at_every_moment "an invite that is accepted while it is taken back" (fun () ->
      let u, org_id, issued = invited () in
      ( (fun () -> accept_org_invite a issued.token ~user_id:u.id),
        (fun () -> revoke_org_invite b issued.invite.id),
        fun mine others -> one_of_them mine others && is_member org_id u = mine ));
  at_every_moment "an invite that is taken back while it is accepted" (fun () ->
      let u, org_id, issued = invited () in
      ( (fun () -> revoke_org_invite a issued.invite.id),
        (fun () -> accept_org_invite b issued.token ~user_id:u.id),
        fun mine others -> one_of_them mine others && is_member org_id u = others ));
  at_every_moment "a member who gets another role and is removed" (fun () ->
      let u = account () and org_id = org () in
      ignore (ok "member" (add_org_member b ~org_id ~user_id:u.id ()));
      ( (fun () -> set_org_member_role a ~org_id ~user_id:u.id "owner"),
        (fun () -> remove_org_member b ~org_id ~user_id:u.id ()),
        fun _ removed -> removed && not (is_member org_id u) ));
  at_every_moment "a member of an organization that is deleted" (fun () ->
      let u = account () and org_id = org () in
      ( (fun () -> add_org_member a ~org_id ~user_id:u.id ()),
        (fun () -> delete_org b org_id),
        fun _ deleted -> deleted && not (is_member org_id u) ));
  at_every_moment "an organization that is deleted while somebody joins" (fun () ->
      let u = account () and org_id = org () in
      ( (fun () -> delete_org a org_id),
        (fun () -> add_org_member b ~org_id ~user_id:u.id ()),
        fun deleted _ -> deleted && not (is_member org_id u) ));
  at_every_moment "a passkey and a copy of it" (fun () ->
      let u = account () in
      let credential = test_passkey_credential ~id:(fresh "key") u.id in
      ignore (ok "passkey" (register_passkey_credential b credential));
      let used : Passkey.assertion =
        { credential = { credential with sign_count = 2l; last_used_at = Some 2_000. }; user_present = true; user_verified = false;
          backup_eligible = false; backed_up = false }
      in
      ((fun () -> login_with_passkey_assertion a used), (fun () -> login_with_passkey_assertion b used), one_of_them));
  at_every_moment "a code of an authenticator app" (fun () ->
      let u = account () in
      let enrolled = ok "totp" (enroll_totp b u.id) in
      let code time = Mfa.totp_code ~time enrolled.totp in
      ignore (ok "confirm" (confirm_totp_enrollment b ~time:1_000. enrolled.enrollment.id ~code:(code 1_000.)));
      let verify t () = verify_totp_factor t ~time:2_000. enrolled.enrollment.id ~code:(code 2_000.) in
      (verify a, verify b, one_of_them));
  at_every_moment "a backup code" (fun () ->
      let u = account () in
      let generated = ok "codes" (regenerate_backup_codes b u.id) in
      let use t () = consume_backup_code t u.id ~code:(List.hd generated.codes) in
      (use a, use b, one_of_them));
  at_every_moment "one address for two accounts" (fun () ->
      let email = fresh "bob" ^ "@example.com" in
      let sign_up t () = create_user t ~email () in
      (sign_up a, sign_up b, one_of_them));
  at_every_moment "one identity for two accounts" (fun () ->
      let mine = account () and others = account () in
      let key = test_verified_email_key (fresh "eve" ^ "@example.com") in
      let attach t (u : user) () = attach_identity t.store.identities ~created_at:1_000. ~user_id:u.id key in
      (attach a mine, attach b others, one_of_them));
  at_every_moment "an address that two accounts add" (fun () ->
      let mine = account () and others = account () and email = fresh "new" ^ "@example.com" in
      let add t (u : user) () = add_email t u.id email in
      (add a mine, add b others, one_of_them));
  at_every_moment "an address that is confirmed while it is removed" (fun () ->
      let u = account () in
      let address = (List.hd u.emails).address in
      let issued = ok "issue" (issue_email_verification b u.id address) in
      let has_it () = match there.users.find_user_by_id u.id with Ok (Some u) -> u.emails <> [] | _ -> true in
      let is_linked () = there.identities.Identity.find (test_verified_email_key address) <> None in
      ( (fun () -> verify_email a issued.token),
        (fun () -> remove_email b ~allow_last:true u.id address),
        fun _ removed -> removed && (not (has_it ())) && not (is_linked ()) ));
  (* what a directory says of Eve, and who joins its group *)
  let directory ?(known = true) () =
    let org_id = org () and name = fresh "eve" in
    let bearer_token = "the secret of " ^ org_id in
    ignore (there.scim.upsert_connection (Result.get_ok (Scim.connection ~id:org_id ~org_id ~bearer_token ())));
    let says t what () =
      let patch = Printf.sprintf {|{"Operations":[{"op":"%s","path":"%s","value":%s}]}|} in
      let meth, path, body =
        match what with
        | `Eve -> (H.POST, "Users", Printf.sprintf {|{"externalId":"eve","userName":"%s","active":true}|} name)
        | `Eve_is_gone -> (H.DELETE, "Users/eve", "")
        | `Name -> (H.PATCH, "Users/eve", patch "replace" "displayName" {|"Eve"|})
        | `Active now -> (H.PATCH, "Users/eve", patch "replace" "active" (string_of_bool now))
        | `Group -> (H.POST, "Groups", {|{"externalId":"eng","displayName":"Engineering","members":["ada"]}|})
        | `Joins who -> (H.PATCH, "Groups/eng", patch "add" "members" (Printf.sprintf {|[{"value":"%s"}]|} who))
      in
      let headers = [ ("authorization", "Bearer " ^ bearer_token); ("content-type", "application/json") ] in
      let answer = Paw.run (scim_paw t ~prefix:"/scim" ()) (H.make_request ~meth ~path:("/scim/" ^ path) ~headers ~body ()) in
      if answer.H.status < 300 then Ok () else Error answer.status
    in
    if known then ignore (says b `Eve ());
    let eve () = Option.get (there.scim.find_user ~connection_id:org_id ~external_id:"eve") in
    let is what =
      let account = Option.get (ok "find" (there.users.find_user_by_username name)) in
      let member = Option.map (fun (m : Org.membership) -> m.status) (there.orgs.find_membership ~org_id ~user_id:account.id) in
      match what with
      | `In -> account.status = Active && member = Some Org.Active_member
      | `Out -> account.status = Disabled && member = Some Org.Disabled
    in
    let members () = (Option.get (there.scim.find_group ~connection_id:org_id ~external_id:"eng")).members in
    (says, eve, is, members)
  in
  at_every_moment "a person who gets a name and is deactivated" (fun () ->
      let says, eve, is, _ = directory () in
      (says a `Name, says b (`Active false), fun mine others -> mine && others && (eve ()).display_name = Some "Eve" && is `Out));
  at_every_moment "a person who is deactivated and gets a name" (fun () ->
      let says, eve, is, _ = directory () in
      (says a (`Active false), says b `Name, fun mine others -> mine && others && (eve ()).display_name = Some "Eve" && is `Out));
  at_every_moment "a person who is activated and deactivated again" (fun () ->
      let says, eve, is, _ = directory () in
      ignore (says b (`Active false) ());
      (says a (`Active true), says b (`Active false), fun mine others -> mine && others && is (if (eve ()).active then `In else `Out)));
  at_every_moment "a person who is activated and taken out" (fun () ->
      let says, _, is, _ = directory () in
      ignore (says b (`Active false) ());
      (says a (`Active true), says b `Eve_is_gone, fun _ others -> others && is `Out));
  at_every_moment "a new person who is sent twice" (fun () ->
      let says, _, is, _ = directory ~known:false () in
      (says a `Eve, says b `Eve, fun mine _ -> mine && is `In));
  at_every_moment "two who come into a group" (fun () ->
      let says, _, _, members = directory () in
      ignore (says b `Group ());
      (says a (`Joins "bob"), says b (`Joins "eve"), fun mine others ->
        mine && others && List.sort compare (members ()) = [ "ada"; "bob"; "eve" ]));
  let sessions what this other =
    at_every_moment what (fun () ->
        let u = account () in
        let old = snd (ok "sign in" (login_with_password b (By_email (List.hd u.emails).address) ~password:"old")) in
        let made = ref [ old ] in
        ( (fun () -> Result.map (fun (_, token) -> made := token :: !made) (this u old)),
          (fun () -> other u old),
          fun _ done_ -> done_ && List.for_all (fun token -> Result.is_error (verify_token b token)) !made ))
  in
  let sign_in (u : user) _ = login_with_password a (By_email (List.hd u.emails).address) ~password:"old" in
  let renew _ old = login_with_token a old in
  let new_password (u : user) _ = set_password b u.id ~password:"new" in
  let close (u : user) _ = Result.map ignore (disable_user b u.id) in
  sessions "a sign-in and a new password" sign_in new_password;
  sessions "a sign-in while the account is closed" sign_in close;
  sessions "a session that is renewed, and a new password" renew new_password;
  sessions "a session that is renewed while the account is closed" renew close;
  let sign_out (u : user) old =
    let is_it (s : session_info) = Result.map (fun (now : session) -> now.sid) (verify_session b old) = Ok s.session_id in
    let session = List.find is_it (ok "sessions" (list_sessions b u.id)) in
    revoke_session b ~user_id:u.id ~session_id:session.session_id
  in
  sessions "a session that is renewed while it is signed out" renew sign_out

let%test "on_login_failure fires (allowed=false, tagged reason) on unknown account + wrong password, not on success" =
  let seen = ref [] in
  let a = make ~secret:"accounts-test-secret" ~store:(memory_store ()) ~password_hasher:test_hasher () in
  on_login_failure a (fun attempt -> if not attempt.allowed then seen := Option.value attempt.reason ~default:"?" :: !seen);
  let _ = create_user a ~username:"ada" ~email:"ada@example.com" ~password:"pw" () in
  let _ = login_with_password a (By_email "nobody@example.com") ~password:"x" in (* user_not_found *)
  let _ = login_with_password a (By_email "ada@example.com") ~password:"wrong" in (* invalid_password *)
  let _ = login_with_password a (By_email "ada@example.com") ~password:"pw" in (* success ⇒ must NOT fire *)
  !seen = [ "invalid_password"; "user_not_found" ]

let%test "default token lifetimes are safe windows, not the 10-minute challenge default" =
  (* guards the footgun: enrollment invites / reset / verify links must not expire in 10 minutes *)
  default_config.reset_token_lifetime >= 86_400.
  && default_config.enroll_token_lifetime >= 7. *. 86_400.
  && default_config.verify_token_lifetime >= 86_400.

let%test "configure require_verified_email blocks login until an email is verified (mutable policy)" =
  let a = make ~secret:"accounts-test-secret-cfg" ~store:(memory_store ()) ~password_hasher:test_hasher () in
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
    make ~secret:"accounts-test-secret-amb" ~store:(memory_store ()) ~password_hasher:test_hasher
      ~config:{ default_config with ambiguous_error_messages = true } ()
  in
  let _ = create_user a ~username:"ada" ~email:"ada@example.com" ~password:"pw" () in
  (* both the missing account and the wrong password return the SAME error — no enumeration via the value *)
  login_with_password a (By_email "nobody@example.com") ~password:"x" = Error Invalid_password
  && login_with_password a (By_email "ada@example.com") ~password:"wrong" = Error Invalid_password

let%test "send_verification_email renders the template and delivers via the ambient transport" =
  let has hay sub =
    let hl = String.length hay and sl = String.length sub in
    let rec go i = i + sl <= hl && (String.sub hay i sl = sub || go (i + 1)) in
    sl = 0 || go 0
  in
  let tr, sent = Fennec_mail.capture () in
  Fennec_mail.set_transport tr;
  let a = make ~secret:"accounts-test-secret-mail" ~store:(memory_store ()) ~password_hasher:test_hasher () in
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

let%test "create_user_verifying_email creates the user AND sends one verification email" =
  let tr, sent = Fennec_mail.capture () in
  Fennec_mail.set_transport tr;
  let a = make ~secret:"accounts-test-secret-cuve" ~store:(memory_store ()) ~password_hasher:test_hasher () in
  set_email_templates a (Mailer.default ~site_name:"Acme" ~from:(Fennec_mail.Address.v ~name:"Acme" "no-reply@acme.test") ());
  ( match create_user_verifying_email a ~username:"ada" ~email:"ada@example.com" ~password:"pw" () with
  | Error _ -> false
  | Ok user ->
    user.username = Some "ada"
    && ( match sent () with
       | [ m ] -> List.exists (fun (ad : Fennec_mail.Address.t) -> ad.email = "ada@example.com") m.Fennec_mail.to_
       | _ -> false ) )

let%test "before_external_login vetoes an external login before a session is minted" =
  let a = make ~secret:"accounts-test-secret" ~store:(Store.minimongo ()) ~password_hasher:test_hasher () in
  before_external_login a (fun ~strategy:_ ~identity ~user:_ -> identity.email <> Some "blocked@x.test");
  let login email =
    let key = identity_ok (Identity.oauth ~provider:"github" ~subject:email) in
    login_with_identity a ~allow_signup:true ~strategy:"github" (external_identity key ~email ~email_verified:true)
  in
  (match login "blocked@x.test" with Error (Login_rejected _) -> true | _ -> false)
  && (match login "ok@x.test" with Ok _ -> true | _ -> false)

let%test "Store.minimongo persists identity links for external login" =
  let store = Store.minimongo () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:test_hasher () in
  let key = identity_ok (Identity.oauth ~provider:"github" ~subject:"ada") in
  let facts = external_identity key ~email:"ada@example.com" ~email_verified:true in
  match login_with_identity a ~allow_signup:true ~strategy:"github" facts with
  | Error _ -> false
  | Ok first -> (
    match login_with_identity a ~strategy:"github" facts with
    | Ok second -> first.user.id = second.user.id && (Store.identities store).find key <> None
    | Error _ -> false)

let%test "register_passkey_credential persists and links the credential" =
  let store = Store.minimongo () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:test_hasher () in
  match create_user a ~username:"ada" () with
  | Error _ -> false
  | Ok user ->
    let credential = test_passkey_credential user.id in
    (match register_passkey_credential a credential with
    | Error _ -> false
    | Ok link ->
      link.user_id = user.id
      && Option.fold ~none:false
           ~some:(fun stored -> same_passkey_credential stored credential)
           ((Store.passkeys store).find credential.id)
      &&
      match Passkey.identity credential with
      | Ok key -> (Store.identities store).find key <> None
      | Error _ -> false)

let%test "login_with_passkey_assertion persists counter update and issues a token" =
  let store = Store.minimongo () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:test_hasher () in
  match create_user a ~username:"ada" () with
  | Error _ -> false
  | Ok user ->
    let credential = test_passkey_credential user.id in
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
             ~some:(fun stored -> same_passkey_credential stored updated)
             ((Store.passkeys store).find credential.id))

let%test "login_with_email_link consumes challenge and signs up" =
  let a = test_accounts () in
  let identity_store = Identity.memory_store () in
  let email = test_email_helper () in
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

let%test "oauth_identity builds provider-scoped facts" =
  let provider =
    match
      OAuth.provider ~name:" GitHub " ~authorize_url:"https://github.test/auth" ~client_id:"client"
        ~redirect_uri:"https://app.test/cb" ()
    with
    | Ok p -> p
    | Error e -> failwith (OAuth.string_of_error e)
  in
  match oauth_identity provider ~subject:"sub" ~email:"ADA@example.com" ~email_verified:true with
  | Error _ -> false
  | Ok facts ->
    Identity.kind facts.key = Identity.OAuth
    && Identity.namespace facts.key = Some "github"
    && facts.email = Some "ada@example.com"
    && facts.email_verified

let%test "login_with_oidc delegates to identity resolver" =
  let a = test_accounts () in
  let identity_store = Identity.memory_store () in
  let key = identity_ok (Identity.oidc ~issuer:"https://idp.example" ~connection:"main" ~subject:"sub") in
  let email_key = identity_ok (Identity.email ~verified:true "ada@example.com") in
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
  let key = identity_ok (Identity.saml ~connection:"corp" ~name_id:"ada@example.com" ()) in
  let email_key = identity_ok (Identity.email ~verified:true "ada@example.com") in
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

let%test "scim_identity uses external id and first email" =
  let connection =
    match Scim.connection ~id:"corp" ~org_id:"org" ~bearer_token:"very-secret-scim-token" () with
    | Ok c -> c
    | Error e -> failwith (Scim.string_of_error e)
  in
  let user =
    match Scim.user ~external_id:"ext-1" ~user_name:"ada" ~emails:[ "ADA@example.com" ] () with
    | Ok u -> u
    | Error e -> failwith (Scim.string_of_error e)
  in
  match scim_identity connection user with
  | Error _ -> false
  | Ok facts ->
    Identity.kind facts.key = Identity.Scim
    && facts.email = Some "ada@example.com"
    && facts.username = Some "ada"

let%test "scim_paw exposes discovery metadata without provisioning auth" =
  let app = scim_paw (test_accounts ()) ~prefix:"/scim" () in
  let get path = H.make_request ~meth:H.GET ~path () in
  let service = Paw.run app (get "/scim/ServiceProviderConfig") in
  let resource_types = Paw.run app (get "/scim/ResourceTypes") in
  let schemas = Paw.run app (get "/scim/Schemas") in
  let users = Paw.run app (get "/scim/Users") in
  service.H.status = 200
  && resource_types.H.status = 200
  && schemas.H.status = 200
  && users.H.status = 401
  && (Paw.run app (get "//scim/%55sers/")).H.status = 401
  && (Paw.run (scim_paw (test_accounts ()) ~prefix:"//scim/" ()) (get "/scim/Users")).H.status = 401
  &&
  match (Json.parse_opt service.H.body, Json.parse_opt resource_types.H.body, Json.parse_opt schemas.H.body) with
  | Some service, Some resource_types, Some schemas ->
    Option.is_some (Json.member "patch" service)
    && Option.is_some (Json.member "Resources" resource_types)
    && Option.is_some (Json.member "Resources" schemas)
  | _ -> false

let%test "scim_paw provisions accounts users memberships and directory state" =
  let store = Store.minimongo () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:test_hasher () in
  let org = match create_org a ~id:"acme" ~name:"Acme" () with Ok org -> org | Error _ -> failwith "org" in
  let connection =
    match Scim.connection ~id:"corp" ~org_id:org.id ~bearer_token:"very-secret-scim-token" () with
    | Ok c -> c
    | Error e -> failwith (Scim.string_of_error e)
  in
  ignore ((Store.scim store).upsert_connection connection);
  let app = scim_paw a ~prefix:"/scim" () in
  let body =
    {|{"externalId":"ext-1","userName":"ada","active":true,"emails":["ada@example.com"],"groups":["eng"]}|}
  in
  let r =
    Paw.run app
      (H.make_request ~meth:H.POST ~path:"/scim/Users"
         ~headers:[ ("authorization", "Bearer very-secret-scim-token"); ("content-type", "application/json") ]
         ~body ())
  in
  let stored_scim = (Store.scim store).find_user ~connection_id:"corp" ~external_id:"ext-1" in
  let stored_user = (Store.users store).find_user_by_email "ada@example.com" in
  r.H.status = 201
  && Option.is_some stored_scim
  &&
  match stored_user with
  | Ok (Some user) ->
    Option.is_some ((Store.orgs store).find_membership ~org_id:"acme" ~user_id:user.id)
    &&
    let key = identity_ok (Identity.scim ~org_id:"acme" ~external_id:"ext-1") in
    Option.is_some ((Store.identities store).find key)
  | _ -> false

let%test "scim_paw applies user and group PATCH operations" =
  let store = Store.minimongo () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:test_hasher () in
  let org = match create_org a ~id:"acme" ~name:"Acme" () with Ok org -> org | Error _ -> failwith "org" in
  let connection =
    match Scim.connection ~id:"corp" ~org_id:org.id ~bearer_token:"very-secret-scim-token" () with
    | Ok c -> c
    | Error e -> failwith (Scim.string_of_error e)
  in
  ignore ((Store.scim store).upsert_connection connection);
  let app = scim_paw a ~prefix:"/scim" () in
  let headers = [ ("authorization", "Bearer very-secret-scim-token"); ("content-type", "application/json") ] in
  let _ =
    Paw.run app
      (H.make_request ~meth:H.POST ~path:"/scim/Users" ~headers
         ~body:
           {|{"externalId":"ext-1","userName":"ada","active":true,"emails":["ada@example.com"],"groups":["eng"]}|}
         ())
  in
  let _ =
    Paw.run app
      (H.make_request ~meth:H.POST ~path:"/scim/Groups" ~headers
         ~body:{|{"externalId":"eng","displayName":"Engineering","members":["ext-1"]}|} ())
  in
  let user_patch =
    Paw.run app
      (H.make_request ~meth:H.PATCH ~path:"/scim/Users/ext-1" ~headers
         ~body:
           {|{"Operations":[{"op":"replace","path":"active","value":false},{"op":"add","path":"emails","value":[{"value":"ADA2@example.com"}]}]}|}
         ())
  in
  let group_patch =
    Paw.run app
      (H.make_request ~meth:H.PATCH ~path:"/scim/Groups/eng" ~headers
         ~body:{|{"Operations":[{"op":"add","path":"members","value":[{"value":"ext-2"}]}]}|} ())
  in
  match
    ( (Store.scim store).find_user ~connection_id:"corp" ~external_id:"ext-1",
      (Store.scim store).find_group ~connection_id:"corp" ~external_id:"eng" )
  with
  | Some user, Some group ->
    user_patch.H.status = 200
    && group_patch.H.status = 200
    && not user.Scim.active
    && user.emails = [ "ada2@example.com"; "ada@example.com" ]
    && group.members = [ "ext-1"; "ext-2" ]
  | _ -> false

(* SCIM deprovision = the IdP offboarding the user. It must OFFBOARD: disabling the Fennec account
   (so it cannot log in again) and killing its live sessions — not merely flip the SCIM sync row's
   [active] flag. These two guards provision a user, mint a live session for the Fennec account, then
   deprovision (PATCH active:false / DELETE) and assert the session is dead ([verify_token]) AND the
   account is disabled (a fresh [finish_login] is rejected). They FAIL on the pre-fix engine, which
   left the Fennec user Active with a live session. *)
let scim_headers_ = [ ("authorization", "Bearer very-secret-scim-token"); ("content-type", "application/json") ]

let scim_deprovision_fixture_ ?allow_deprovision () =
  let store = Store.minimongo () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:test_hasher ~validate_every_request:false () in
  let org = match create_org a ~id:"acme" ~name:"Acme" () with Ok org -> org | Error _ -> failwith "org" in
  let connection =
    match Scim.connection ?allow_deprovision ~id:"corp" ~org_id:org.id ~bearer_token:"very-secret-scim-token" () with
    | Ok c -> c
    | Error e -> failwith (Scim.string_of_error e)
  in
  ignore ((Store.scim store).upsert_connection connection);
  let app = scim_paw a ~prefix:"/scim" () in
  let _ =
    Paw.run app
      (H.make_request ~meth:H.POST ~path:"/scim/Users" ~headers:scim_headers_
         ~body:{|{"externalId":"ext-1","userName":"ada","active":true,"emails":["ada@example.com"],"groups":[]}|}
         ())
  in
  (* the provisioned Fennec account, and a live session minted for it (SCIM users have no password,
     so mint via finish_login — the same session a SCIM/OIDC login would yield) *)
  match (Store.users store).find_user_by_email "ada@example.com" with
  | Ok (Some user) -> (
    match finish_login a ~strategy:"scim" user with
    | Ok (_, token) -> (a, app, user, token)
    | Error e -> failwith (string_of_error e))
  | _ -> failwith "scim user not provisioned"

(* a fresh login attempt for the (now-deprovisioned) account: re-fetch the record (a real login path
   loads the user) and try to mint a session. A Disabled account is rejected. *)
let attempt_fresh_login_ a uid =
  match find_required_user a uid with
  | Error _ as e -> e
  | Ok user -> Result.map (fun _ -> ()) (finish_login a ~strategy:"scim" user)

let%test "scim PATCH active:false disables the Fennec account and kills its live sessions" =
  let a, app, user, token = scim_deprovision_fixture_ () in
  (* the session authenticates before deprovision *)
  verify_token a token = Ok user.id
  && (let r =
        Paw.run app
          (H.make_request ~meth:H.PATCH ~path:"/scim/Users/ext-1" ~headers:scim_headers_
             ~body:{|{"Operations":[{"op":"replace","path":"active","value":false}]}|} ())
      in
      r.H.status = 200)
  (* the live session is terminated and the account can no longer start a new one *)
  && verify_token a token = Error Invalid_token
  && (match find_required_user a user.id with Ok u -> u.status = Disabled | Error _ -> false)
  && attempt_fresh_login_ a user.id = Error (Login_rejected "Account is not active")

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
  let away = make ~secret:"accounts-test-secret" ~store:(Store.unavailable "away") ~password_hasher:test_hasher () in
  Hunt_unit.check "nobody is sent away because the store cannot be asked" (session_lives away ~user_id:u.id ~session_id)

let%test_unit "whoever changes the account stays signed in where they do it, with the cookie and the token that they have" =
  let ok what = function Ok x -> x | Error e -> failwith (what ^ ": " ^ string_of_error e) in
  let on (store_name, (store : store)) ~validate_every_request =
    let make () = make ~secret:"accounts-test-secret" ~store ~password_hasher:test_hasher ~validate_every_request () in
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
      List.iter (on ~validate_every_request) [ ("in memory", memory_store ()); ("in a database", Store.minimongo ()) ])
    [ false; true ]

let%test_unit "of the last two ways to sign in one stays, though two servers are asked at once" =
  let store = memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:test_hasher () in
  let u = Result.get_ok (create_user a ~username:"ada" ()) in
  let key provider = Result.get_ok (Identity.oauth ~provider ~subject:"ada") in
  let github = key "github" and gitlab = key "gitlab" in
  List.iter (fun key -> ignore (store.identities.Identity.attach ~created_at:1. ~user_id:u.id key)) [ github; gitlab ];
  (* a store that decides by what it has read a moment ago, when the other one was still there *)
  let identities = { store.identities with Identity.detach = (fun ?allow_last:_ ~user_id key -> store.identities.Identity.detach ~allow_last:true ~user_id key) } in
  let late = make ~secret:"accounts-test-secret" ~store:{ store with identities } ~password_hasher:test_hasher () in
  Hunt_unit.check "the first goes" (Result.is_ok (unlink_identity late u.id github));
  Hunt_unit.check "the last does not" (Result.is_error (unlink_identity late u.id gitlab));
  Hunt_unit.check "and is there" (List.length (Result.get_ok (linked_identities a u.id)) = 1);
  Hunt_unit.check "unless that is meant" (Result.is_ok (unlink_identity late ~allow_last:true u.id gitlab))

let%test_unit "in every store a password is only set in the place of the one that it was decided by" =
  let on (store_name, (store : store)) =
    let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:test_hasher () in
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
  List.iter on [ ("in memory", memory_store ()); ("in a database", Store.minimongo ()) ]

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

let%fixture scim_ask_ app ?body meth path =
  (Paw.run app (H.make_request ~meth ~path:("/scim/" ^ path) ~headers:scim_headers_ ?body ())).H.status

let%fixture scim_person_ ?(active = true) name =
  Printf.sprintf {|{"externalId":"ext-1","userName":"%s","active":%b,"emails":["%s@example.com"],"groups":[]}|} name active name

let%test_unit "the account follows the directory, and what has been decided here stays" =
  let a, app, user, _ = scim_deprovision_fixture_ () in
  let patch name value () =
    scim_ask_ app H.PATCH "Users/ext-1" ~body:(Printf.sprintf {|{"Operations":[{"op":"replace","path":"%s","value":%s}]}|} name value)
  in
  let deactivate = patch "active" "false" and activate = patch "active" "true" and rename = patch "displayName" {|"Ada"|} in
  let create () = scim_ask_ app H.POST "Users" ~body:(scim_person_ "ada") in
  let state () =
    match (find_required_user a user.id, a.store.orgs.find_membership ~org_id:"acme" ~user_id:user.id) with
    | Ok u, Some m -> Printf.sprintf "%s, %s %s" (string_of_user_status u.status) (if m.status = Org.Active_member then "in as" else "out as") m.role
    | _ -> "not found"
  in
  let says what asked ~answer ~expected =
    Hunt_unit.check_eq (what ^ ": the answer") ~show:string_of_int ~expected:answer ~got:(asked ());
    Hunt_unit.check_eq what ~show:Fun.id ~expected ~got:(state ())
  in
  says "deactivated" deactivate ~answer:200 ~expected:"disabled, out as member";
  says "activated again" activate ~answer:200 ~expected:"active, in as member";
  ignore (set_org_member_role a ~org_id:"acme" ~user_id:user.id "viewer");
  says "another name" rename ~answer:200 ~expected:"active, in as viewer";
  says "deleted" (fun () -> scim_ask_ app H.DELETE "Users/ext-1") ~answer:204 ~expected:"disabled, out as viewer";
  says "and gone" rename ~answer:404 ~expected:"disabled, out as viewer";
  says "sent anew" create ~answer:201 ~expected:"active, in as viewer";
  ignore (disable_user a user.id);
  says "disabled here, and sent once more" create ~answer:201 ~expected:"disabled, in as viewer";
  ignore (suspend_user a user.id);
  says "deactivated while it is suspended here" deactivate ~answer:200 ~expected:"suspended, out as viewer";
  says "activated while it is suspended here" activate ~answer:200 ~expected:"suspended, in as viewer"

let%test_unit "whoever cannot get an account is not known to the directory's side either, and gets one later" =
  let a, app, ada, _ = scim_deprovision_fixture_ () in
  ignore (scim_ask_ app H.DELETE "Users/ext-1");
  let person = {|{"externalId":"ext-2","userName":"ada","active":true}|} in
  let known () = scim_ask_ app H.GET "Users/ext-2" and named name = Result.get_ok (a.store.users.find_user_by_username name) in
  Hunt_unit.check "the name is taken" (scim_ask_ app H.POST "Users" ~body:person = 400 && known () = 404);
  ignore (set_username a ada.id (Some "ada.old"));
  Hunt_unit.check "it is free" (scim_ask_ app H.POST "Users" ~body:person = 201 && known () = 200);
  Hunt_unit.check "an account of its own" (match named "ada" with Some u -> u.id <> ada.id && u.status = Active | None -> false);
  let eve active = Printf.sprintf {|{"externalId":"ext-3","userName":"eve","active":%b}|} active in
  Hunt_unit.check "not active yet, so no account" (scim_ask_ app H.POST "Users" ~body:(eve false) = 201 && named "eve" = None);
  Hunt_unit.check "active now" (scim_ask_ app H.PUT "Users/ext-3" ~body:(eve true) = 201 && named "eve" <> None)

let%test "a directory that may not close accounts does not, whichever way it asks" =
  let a, app, user, _ = scim_deprovision_fixture_ ~allow_deprovision:false () in
  let is_active () = match find_required_user a user.id with Ok u -> u.status = Active | Error _ -> false in
  scim_ask_ app H.PUT "Users/ext-1" ~body:(scim_person_ ~active:false "ada") = 201
  && is_active ()
  && scim_ask_ app H.DELETE "Users/ext-1" = 204
  && is_active ()

let%test "scim DELETE /Users disables the Fennec account and kills its live sessions" =
  let a, app, user, token = scim_deprovision_fixture_ () in
  verify_token a token = Ok user.id
  && (let r =
        Paw.run app (H.make_request ~meth:H.DELETE ~path:"/scim/Users/ext-1" ~headers:scim_headers_ ())
      in
      r.H.status = 204)
  && verify_token a token = Error Invalid_token
  && (match find_required_user a user.id with Ok u -> u.status = Disabled | Error _ -> false)
  && attempt_fresh_login_ a user.id = Error (Login_rejected "Account is not active")

let%test "paw assigns user_id from signed login cookie" =
  let a = test_accounts () in
  match create_user a ~username:"ada" ~password:"pw" () with
  | Error _ -> false
  | Ok u -> (
    match login_with_password a (By_username "ada") ~password:"pw" with
    | Error _ -> false
    | Ok (_, token) ->
      let c0 = Conn.make (req_ "/") in
      let c1 = Conn.text (set_login_cookie a c0 token) "ok" in
      let set_cookie = match Paw.Headers.get_all (finalize_ c1).H.headers "set-cookie" with s :: _ -> s | [] -> "" in
      let c2 = paw a () (Conn.make (req_ ~headers:[ ("Cookie", cookie_kv_ set_cookie) ] "/")) in
      user_id c2 = Some u.id)

let%test "session_doc exposes the current account without secret material" =
  let a = test_accounts () in
  match create_user a ~username:"ada" ~email:"ada@example.com" ~password:"pw" () with
  | Error _ -> false
  | Ok u -> (
    match login_with_password a (By_username "ada") ~password:"pw" with
    | Error _ -> false
    | Ok (_, token) ->
      let c = paw a () (Conn.make (req_ ~headers:[ ("Cookie", a.cookie ^ "=" ^ token) ] "/me")) in
      match session_doc a c with
      | Error _ -> false
      | Ok doc -> (
        match (Bson.get_string doc "userId", Bson.get doc "user", Bson.get doc "authContext") with
        | Some uid, Some (Bson.Document user_fields), Some (Bson.Document _) ->
          uid = u.id
          && List.assoc_opt "passwordHash" user_fields = None
          && List.assoc_opt "services" user_fields = None
          && Option.fold ~none:false
               ~some:(function Bson.String username -> username = "ada" | _ -> false)
               (List.assoc_opt "username" user_fields)
        | _ -> false))

let%test "session_paw works standalone and marks the response private" =
  let a = test_accounts () in
  match create_user a ~username:"ada" ~password:"pw" () with
  | Error _ -> false
  | Ok u -> (
    match login_with_password a (By_username "ada") ~password:"pw" with
    | Error _ -> false
    | Ok (_, token) ->
      let r = Paw.run (session_paw a ~path:"/me" ()) (req_ ~headers:[ ("Cookie", a.cookie ^ "=" ^ token) ] "/me") in
      r.H.status = 200
      && Paw.Headers.get r.H.headers "cache-control" = Some "no-store"
      && (match Bson_json.of_string r.H.body with
         | Bson.Document _ as doc -> Bson.get_string doc "userId" = Some u.id
         | _ -> false))

let%test "password_reset_request_paw sends only existing reset tokens and redirects" =
  let a = test_accounts () in
  let _ = create_user a ~username:"ada" ~email:"ada@example.com" ~password:"pw" () in
  let sent = ref None in
  let app =
    password_reset_request_paw a ~path:"/forgot" ~success:"/sent" ~error:"/error"
      ~send:(fun reset -> sent := Some reset.token)
      ()
  in
  let existing = Paw.run app (post_form_ "/forgot" "email=ada%40example.com") in
  let missing = Paw.run app (post_form_ "/forgot" "email=missing%40example.com") in
  existing.H.status = 303 && location_ existing = Some "/sent" && Option.is_some !sent
  && missing.H.status = 303 && location_ missing = Some "/sent"

let%test "password_reset_request_paw: that a mail could not be sent does not tell who has an account" =
  let a = test_accounts () in
  let _ = create_user a ~username:"ada" ~email:"ada@example.com" ~password:"pw" () in
  let app = password_reset_request_paw a ~path:"/forgot" ~success:"/sent" ~error:"/error" ~send:(fun _ -> failwith "mail.example.com does not answer") () in
  let answer email = let r = Paw.run app (post_form_ "/forgot" ("email=" ^ email)) in (r.H.status, location_ r, r.H.body) in
  answer "ada%40example.com" = answer "missing%40example.com"

let%test "email_otp_request_paw: why a mail could not be sent is for the log" =
  let app = email_otp_request_paw (test_accounts ()) ~path:"/code" ~success:"/sent" ~error:"/error" ~send:(fun _ -> failwith "mail.example.com does not answer") () in
  let r = Paw.run app (post_form_ "/code" "email=ada%40example.com") in
  r.H.status = 500 && not (Hunt_unit.contains r.H.body "example.com")

let%test "password_reset_paw sets a login cookie after consuming a reset token" =
  let a = test_accounts () in
  match create_user a ~username:"ada" ~email:"ada@example.com" ~password:"old" () with
  | Error _ -> false
  | Ok _ -> (
    match issue_password_reset a "ada@example.com" with
    | Error _ | Ok None -> false
    | Ok (Some reset) ->
      let app = password_reset_paw a ~path:"/reset" ~success:"/" ~error:"/reset-error" () in
      let body = "token=" ^ H.percent_encode (Challenge.token_to_string reset.token) ^ "&password=new" in
      let r = Paw.run app (post_form_ "/reset" body) in
      r.H.status = 303
      && location_ r = Some "/"
      && Paw.Headers.mem r.H.headers "set-cookie"
      && Result.is_ok (login_with_password a (By_username "ada") ~password:"new"))

let%test "password_reset_paw redirects to MFA without setting a login cookie" =
  let store = memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:test_hasher () in
  match create_user a ~username:"ada" ~email:"ada@example.com" ~password:"old" () with
  | Error _ -> false
  | Ok u -> (
    ignore (store.mfa.Mfa.upsert (test_active_totp u.id));
    match issue_password_reset a "ada@example.com" with
    | Error _ | Ok None -> false
    | Ok (Some reset) ->
      let app = password_reset_paw a ~path:"/reset" ~success:"/" ~error:"/error" ~mfa_required:"/mfa" () in
      let body = "token=" ^ H.percent_encode (Challenge.token_to_string reset.token) ^ "&password=new" in
      let r = Paw.run app (post_form_ "/reset" body) in
      r.H.status = 303 && mfa_redirect_ok_ a u.id r
      && not (Paw.Headers.mem r.H.headers "set-cookie"))

let%test "enrollment_paw sets the first password and login cookie" =
  let a = test_accounts () in
  match create_user a ~username:"ada" ~email:"ada@example.com" () with
  | Error _ -> false
  | Ok u -> (
    match issue_enrollment a u.id with
    | Error _ -> false
    | Ok enrollment ->
      let app = enrollment_paw a ~path:"/enroll" ~success:"/" ~error:"/error" () in
      let body = "token=" ^ H.percent_encode (Challenge.token_to_string enrollment.token) ^ "&password=pw" in
      let r = Paw.run app (post_form_ "/enroll" body) in
      r.H.status = 303
      && location_ r = Some "/"
      && Paw.Headers.mem r.H.headers "set-cookie"
      && Result.is_ok (login_with_password a (By_username "ada") ~password:"pw"))

let%test "email_verification_request_paw requires a logged-in user and sends a token" =
  let a = test_accounts () in
  match create_user a ~username:"ada" ~email:"ada@example.com" ~password:"pw" () with
  | Error _ -> false
  | Ok _ -> (
    match login_with_password a (By_username "ada") ~password:"pw" with
    | Error _ -> false
    | Ok (_, token) ->
      let sent = ref None in
      let app =
        Paw.seq
          [
            paw a ();
            email_verification_request_paw a ~path:"/verify/request" ~success:"/sent" ~error:"/error"
              ~send:(fun issued -> sent := Some issued.token)
              ();
          ]
      in
      let r =
        Paw.run app
          (H.make_request ~meth:H.POST ~path:"/verify/request"
             ~headers:
               [
                 ("content-type", "application/x-www-form-urlencoded");
                 ("Cookie", a.cookie ^ "=" ^ token);
               ]
             ~body:"email=ada%40example.com" ())
      in
      r.H.status = 303 && location_ r = Some "/sent" && Option.is_some !sent)

let%test "email_verification_paw verifies email and sets a login cookie" =
  let a = test_accounts () in
  match create_user a ~username:"ada" ~email:"ada@example.com" ~password:"pw" () with
  | Error _ -> false
  | Ok u -> (
    match issue_email_verification a u.id "ada@example.com" with
    | Error _ -> false
    | Ok issued ->
      let app = email_verification_paw a ~path:"/verify" ~success:"/" ~error:"/verify-error" () in
      let r =
        Paw.run app
          (H.make_request ~meth:H.GET ~path:"/verify"
             ~query_string:("token=" ^ H.percent_encode (Challenge.token_to_string issued.token))
             ())
      in
      let verified =
        match a.store.users.find_user_by_id u.id with
        | Ok (Some user) -> List.exists (fun e -> e.address = "ada@example.com" && e.verified) user.emails
        | _ -> false
      in
      r.H.status = 302
      && location_ r = Some "/"
      && Paw.Headers.mem r.H.headers "set-cookie"
      && verified)

let%test "email_verification_paw redirects to MFA without setting a login cookie" =
  let store = memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:test_hasher () in
  match create_user a ~username:"ada" ~email:"ada@example.com" ~password:"pw" () with
  | Error _ -> false
  | Ok u -> (
    ignore (store.mfa.Mfa.upsert (test_active_totp u.id));
    match issue_email_verification a u.id "ada@example.com" with
    | Error _ -> false
    | Ok issued ->
      let app = email_verification_paw a ~path:"/verify" ~success:"/" ~error:"/error" ~mfa_required:"/mfa" () in
      let r =
        Paw.run app
          (H.make_request ~meth:H.GET ~path:"/verify"
             ~query_string:("token=" ^ H.percent_encode (Challenge.token_to_string issued.token))
             ())
      in
      r.H.status = 302 && mfa_redirect_ok_ a u.id r
      && not (Paw.Headers.mem r.H.headers "set-cookie"))

let%test "email magic-link paws issue and consume a login token" =
  let a = test_accounts () in
  let sent = ref None in
  let request =
    email_login_link_request_paw a ~path:"/email/request" ~success:"/sent" ~error:"/error"
      ~send:(fun issued -> sent := Some issued.token)
      ()
  in
  let requested = Paw.run request (post_form_ "/email/request" "email=ada%40example.com") in
  match !sent with
  | None -> false
  | Some token ->
    let consume = email_login_link_paw a ~allow_signup:true ~path:"/email/login" ~success:"/" ~error:"/error" () in
    let consumed =
      Paw.run consume
        (H.make_request ~meth:H.GET ~path:"/email/login"
           ~query_string:("token=" ^ H.percent_encode (Challenge.token_to_string token))
           ())
    in
    requested.H.status = 303
    && location_ requested = Some "/sent"
    && consumed.H.status = 302 (* the link is followed with a GET *)
    && location_ consumed = Some "/"
    && Paw.Headers.mem consumed.H.headers "set-cookie"

let%test "email magic-link paw redirects to MFA without setting a login cookie" =
  let store = memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:test_hasher () in
  match create_user a ~username:"ada" ~email:"ada@example.com" ~password:"pw" () with
  | Error _ -> false
  | Ok u ->
    ignore (store.mfa.Mfa.upsert (test_active_totp u.id));
    let email = email_service a () in
    let address = match Email.normalize "ada@example.com" with Ok address -> address | Error _ -> assert false in
    (match Email.issue_login_link email (Email.binding address) with
    | Error _ -> false
    | Ok issued ->
      let consume =
        email_login_link_paw a ~allow_signup:true ~mfa_required:"/mfa" ~path:"/email/login" ~success:"/"
          ~error:"/error" ()
      in
      let r =
        Paw.run consume
          (H.make_request ~meth:H.GET ~path:"/email/login"
             ~query_string:("token=" ^ H.percent_encode (Challenge.token_to_string issued.token))
             ())
      in
      r.H.status = 302 && mfa_redirect_ok_ a u.id r
      && not (Paw.Headers.mem r.H.headers "set-cookie"))

let%test "email otp paws issue and consume one-time codes" =
  let a = test_accounts () in
  let sent = ref None in
  let request =
    email_otp_request_paw a ~path:"/otp/request" ~success:"/sent" ~error:"/error"
      ~send:(fun issued -> sent := Some (issued.token, issued.code))
      ()
  in
  let requested = Paw.run request (post_form_ "/otp/request" "email=ada%40example.com") in
  match !sent with
  | None -> false
  | Some (token, code) ->
    let consume = email_otp_paw a ~allow_signup:true ~path:"/otp/login" ~success:"/" ~error:"/error" () in
    let body = "token=" ^ H.percent_encode (Challenge.token_to_string token) ^ "&code=" ^ H.percent_encode code in
    let consumed = Paw.run consume (post_form_ "/otp/login" body) in
    requested.H.status = 303
    && location_ requested = Some "/sent"
    && consumed.H.status = 303
    && location_ consumed = Some "/"
    && Paw.Headers.mem consumed.H.headers "set-cookie"

let%test "email otp paw redirects to MFA without setting a login cookie" =
  let store = memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:test_hasher () in
  match create_user a ~username:"ada" ~email:"ada@example.com" ~password:"pw" () with
  | Error _ -> false
  | Ok u ->
    ignore (store.mfa.Mfa.upsert (test_active_totp u.id));
    let email = email_service a () in
    let address = match Email.normalize "ada@example.com" with Ok address -> address | Error _ -> assert false in
    (match Email.issue_otp email (Email.binding address) with
    | Error _ -> false
    | Ok issued ->
      let consume =
        email_otp_paw a ~allow_signup:true ~mfa_required:"/mfa" ~path:"/otp/login" ~success:"/"
          ~error:"/error" ()
      in
      let body =
        "token=" ^ H.percent_encode (Challenge.token_to_string issued.token) ^ "&code="
        ^ H.percent_encode issued.code
      in
	      let r = Paw.run consume (post_form_ "/otp/login" body) in
	      r.H.status = 303 && mfa_redirect_ok_ a u.id r
	      && not (Paw.Headers.mem r.H.headers "set-cookie"))

let%test "mfa_totp_paw completes step-up and sets a login cookie" =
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
      | Ok active -> (
        match login_with_password_completion a (By_username "ada") ~password:"pw" with
        | Ok (Step_up_required step_up) ->
          let code = Mfa.totp_code setup.totp in
          let body =
            "mfaToken=" ^ H.percent_encode (Challenge.token_to_string step_up.step_up.token)
            ^ "&factor=" ^ H.percent_encode active.id ^ "&code=" ^ H.percent_encode code
          in
          let r =
            Paw.run
              (mfa_totp_paw a ~path:"/mfa/totp" ~success:"/" ~error:"/mfa" ())
              (post_form_ "/mfa/totp" body)
          in
          r.H.status = 303
          && location_ r = Some "/"
          &&
          (match Paw.Headers.get_all r.H.headers "set-cookie" with
          | set_cookie :: _ ->
            let c = paw a () (Conn.make (req_ ~headers:[ ("Cookie", cookie_kv_ set_cookie) ] "/")) in
            user_id c = Some user.id
          | [] -> false)
        | _ -> false)))

let%test_unit "whoever has the password of somebody else gets to try a few codes and no more" =
  let a, account, later = with_authenticators_ () in
  let uid, factor, code, sign_in = account "ada" in
  let backup = List.nth (Result.get_ok (regenerate_backup_codes a ~count:2 uid)).codes in
  let pages = Paw.seq [ mfa_totp_paw a ~path:"/code" ~success:"/" ~error:"/again" (); mfa_backup_code_paw a ~path:"/backup" ~success:"/" ~error:"/again" () ] in
  let opens page token code =
    let form = Printf.sprintf "mfaToken=%s&factor=%s&code=%s" (H.percent_encode (Challenge.token_to_string token)) factor code in
    Paw.Headers.mem (Paw.run pages (post_form_ page form)).H.headers "set-cookie"
  in
  let wrong = no_code_ [ code (); code ~steps:1 (); code ~steps:2 () ] in
  let guess page times token = Hunt_unit.check "a wrong one" (not (List.exists (fun _ -> opens page token wrong) (List.init times Fun.id))) in
  let typo = sign_in () in
  guess "/code" 4 typo;
  Hunt_unit.check "after four wrong ones the right one" (opens "/code" typo (code ()));
  let again = sign_in () in
  guess "/backup" 4 again;
  Hunt_unit.check "and then the count begins anew" (opens "/backup" again (backup 0));
  let guessed = sign_in () in
  guess "/code" 3 guessed;
  guess "/backup" 2 guessed;
  Hunt_unit.check "after five not even the right one, and signing in anew gives no new tries"
    (not (opens "/code" (sign_in ()) (code ~steps:1 ()) || opens "/backup" (sign_in ()) (backup 1)));
  later 900.;
  Hunt_unit.check "that sign-in is over" (not (opens "/code" guessed (code ~steps:1 ())));
  Hunt_unit.check "but some minutes later another one is good" (opens "/code" (sign_in ()) (code ~steps:1 ()))

let%test_unit "whoever has not come past the password can neither try a code nor use up the tries of its owner" =
  let a, account, _ = with_authenticators_ () in
  let _, factor, code, ada = account "ada" and _, _, _, eve = account "eve" in
  let right = code () in
  let tries token code = Result.is_ok (complete_login_step_up_totp a token ~totp_id:factor ~code) in
  let made_up = Challenge.token_of_string "made.up" in
  List.iter (fun token -> ignore (tries token (no_code_ [ right ]))) (made_up :: List.init 9 (fun _ -> eve ()));
  Hunt_unit.check "not by a token that is none" (not (tries made_up right));
  Hunt_unit.check "nor by the sign-in of somebody else" (not (tries (eve ()) right));
  Hunt_unit.check "and the code is still good for its owner" (tries (ada ()) right)

let%test "mfa_backup_code_paw completes step-up and consumes one backup code" =
  let a = make ~secret:"accounts-test-secret" ~store:(Store.minimongo ()) ~password_hasher:test_hasher () in
  match create_user a ~username:"ada" ~password:"pw" () with
  | Error _ -> false
  | Ok user -> (
    match regenerate_backup_codes a ~count:1 user.id with
    | Error _ -> false
    | Ok backup -> (
      match (backup.codes, login_with_password_completion a (By_username "ada") ~password:"pw") with
      | code :: _, Ok (Step_up_required step_up) ->
        let body =
          "mfaToken=" ^ H.percent_encode (Challenge.token_to_string step_up.step_up.token)
          ^ "&code=" ^ H.percent_encode code
        in
        let r =
          Paw.run
            (mfa_backup_code_paw a ~path:"/mfa/backup" ~success:"/" ~error:"/mfa" ())
            (post_form_ "/mfa/backup" body)
        in
        r.H.status = 303
        && location_ r = Some "/"
        && Paw.Headers.mem r.H.headers "set-cookie"
        && consume_backup_code a user.id ~code = Error (Login_rejected "Incorrect MFA code")
      | _ -> false))

let%test "passkey registration option paw emits browser JSON for the current user" =
  let a = test_accounts () in
  match create_user a ~username:"ada" ~password:"pw" () with
  | Error _ -> false
  | Ok _ -> (
    match login_with_password a (By_username "ada") ~password:"pw" with
    | Error _ -> false
    | Ok (_, token) ->
      let app = passkey_registration_options_paw a (passkey_rp_ ()) ~path:"/passkeys/register/options" () in
      let r =
        Paw.run app
          (req_ ~headers:[ ("Cookie", a.cookie ^ "=" ^ token) ] "/passkeys/register/options")
      in
      r.H.status = 200
      && Paw.Headers.get r.H.headers "cache-control" = Some "no-store"
      &&
      match Json.parse_opt r.H.body with
      | Some json -> Option.is_some (json_member_string "token" json) && Option.is_some (Json.member "publicKey" json)
      | None -> false)

let%test "passkey registration finish paw rejects malformed JSON cleanly" =
  let a = test_accounts () in
  match create_user a ~username:"ada" ~password:"pw" () with
  | Error _ -> false
  | Ok _ -> (
    match login_with_password a (By_username "ada") ~password:"pw" with
    | Error _ -> false
    | Ok (_, token) ->
      let app = passkey_registration_finish_paw a (passkey_rp_ ()) ~path:"/passkeys/register/finish" () in
      let r =
        Paw.run app
          (H.make_request ~meth:H.POST ~path:"/passkeys/register/finish"
             ~headers:[ ("Cookie", a.cookie ^ "=" ^ token); ("content-type", "application/json") ]
             ~body:{|{"token":"bad"}|} ())
      in
      r.H.status = 400 && Option.is_some (Json.parse_opt r.H.body))

let%test "whose session is over registers no passkey, though the cookie is still good" =
  let a = test_accounts () in
  let u = Result.get_ok (create_user a ~username:"ada" ~password:"pw" ()) in
  let _, token = Result.get_ok (login_with_password a (By_id u.id) ~password:"pw") in
  let rp = passkey_rp_ () in
  let app = Paw.seq [ passkey_registration_options_paw a rp ~path:"/options" (); passkey_registration_finish_paw a rp ~path:"/finish" () ] in
  let status meth path = (Paw.run app (H.make_request ~meth ~path ~headers:[ ("cookie", a.cookie ^ "=" ^ token) ] ~body:{|{"token":"bad"}|} ())).H.status in
  let both () = (status H.GET "/options", status H.POST "/finish") in
  let before = both () in
  ignore (logout_other_clients a u.id);
  before = (200, 400) && both () = (401, 401)

let%test "oauth route helpers redirect to provider then resolve callback" =
  let a = test_accounts () in
  let provider = oauth_provider_ () in
  let authorize = oauth_authorize_paw a provider ~path:"/oauth/start" ~error:"/oauth/error" () in
  let browser = browser_ () in
  let start = browser authorize "/oauth/start" "" in
  match Option.bind (location_ start) (fun url -> query_param_ url "state") with
  | None -> false
  | Some state ->
    let key = match Identity.oauth ~provider:"github" ~subject:"ada" with Ok key -> key | Error _ -> assert false in
    let callback =
      oauth_callback_paw a provider ~path:"/oauth/callback" ~success:"/" ~error:"/oauth/error"
        ~exchange:(fun (_state : OAuth.state) ~code ->
          if code = "ok" then Ok (external_identity key ~email:"ada@example.com" ~email_verified:true)
          else Error (Login_rejected "bad_code"))
        ()
    in
    let r =
      browser callback "/oauth/callback" ("code=ok&state=" ^ H.percent_encode state)
    in
    r.H.status = 302 && location_ r = Some "/" && Paw.Headers.mem r.H.headers "set-cookie"

(* a provider role_map that yields an INVALID role string must not silently vanish: the login still
   completes (the session is already valid), but the dropped role-map failure is surfaced as a
   Role_change / Failure audit event (the D3 observability fix). *)
let%test "oauth callback role_map failure is surfaced to the audit log, login still succeeds" =
  let store = Store.minimongo () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:test_hasher () in
  let provider = oauth_provider_ () in
  let authorize = oauth_authorize_paw a provider ~path:"/oauth/start" ~error:"/oauth/error" () in
  let browser = browser_ () in
  let start = browser authorize "/oauth/start" "" in
  match Option.bind (location_ start) (fun url -> query_param_ url "state") with
  | None -> false
  | Some state ->
    let key = match Identity.oauth ~provider:"github" ~subject:"ada" with Ok key -> key | Error _ -> assert false in
    let callback =
      oauth_callback_paw a provider ~path:"/oauth/callback" ~success:"/" ~error:"/oauth/error"
        ~role_map:(fun _facts -> [ "not a valid role!" ])
        ~exchange:(fun (_state : OAuth.state) ~code ->
          if code = "ok" then Ok (external_identity key ~email:"ada@example.com" ~email_verified:true)
          else Error (Login_rejected "bad_code"))
        ()
    in
    let r =
      browser callback "/oauth/callback" ("code=ok&state=" ^ H.percent_encode state)
    in
    (* login still succeeds — the role-map failure is non-fatal *)
    r.H.status = 302
    && location_ r = Some "/"
    && Paw.Headers.mem r.H.headers "set-cookie"
    &&
    (* …and a Role_change / Failure audit event was recorded for the new user *)
    match (Store.users store).find_user_by_email "ada@example.com" with
    | Ok (Some user) -> (
      match Audit.list ~target_user_id:user.id ~kind:Audit.Role_change (Store.audit store) with
      | [ event ] ->
        (match event.outcome with Audit.Failure _ -> true | _ -> false)
        && event.actor = Audit.System "sso-role-map"
        && List.assoc_opt "action" event.metadata = Some "sso_role_map"
        && List.assoc_opt "roles" event.metadata = Some "not a valid role!"
      | _ -> false)
    | _ -> false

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

let%test "oidc route helpers redirect to provider then resolve callback" =
  let a = test_accounts () in
  let connection = oidc_connection_ () in
  let authorize = oidc_authorize_paw a connection ~path:"/oidc/start" ~error:"/oidc/error" () in
  let browser = browser_ () in
  let start = browser authorize "/oidc/start" "" in
  match Option.bind (location_ start) (fun url -> query_param_ url "state") with
  | None -> false
  | Some state ->
    let callback =
      oidc_callback_paw a connection ~path:"/oidc/callback" ~success:"/" ~error:"/oidc/error"
        ~exchange:(fun (state : Oidc.state) ~code ->
          if code <> "ok" then Error (Login_rejected "bad_code")
          else
            let claims =
              {
                Oidc.issuer = "https://idp.test";
                subject = "ada";
                audience = [ "client" ];
                authorized_party = None;
                expires_at = Unix.gettimeofday () +. 600.;
                not_before = None;
                issued_at = None;
                nonce = Some state.nonce;
                email = Some "ada@example.com";
                email_verified = Some true;
                hosted_domain = None;
                tenant = None;
                groups = [];
              }
            in
            Result.map_error (fun e -> Login_rejected (Oidc.string_of_error e))
              (Oidc.validate_claims connection state claims))
        ()
    in
    let r =
      browser callback "/oidc/callback" ("code=ok&state=" ^ H.percent_encode state)
    in
    r.H.status = 302 && location_ r = Some "/" && Paw.Headers.mem r.H.headers "set-cookie"

(* An answer of a provider comes by an address. Eve lets the provider answer her, keeps the address for herself, and gets Ada to open it. *)
let%fixture providers_ ?(oidc = oidc_connection_ ()) a =
  let oauth = oauth_provider_ () in
  let subject code = if code = "" then Error (Login_rejected "no code") else Ok code in
  let oauth_facts _ ~code =
    Result.map (fun subject -> external_identity (Result.get_ok (Identity.oauth ~provider:"github" ~subject))) (subject code)
  in
  let oidc_facts (state : Oidc.state) ~code =
    let claims subject =
      let email = if String.contains subject '@' then Some subject else None in
      { Oidc.issuer = "https://idp.test"; subject; audience = [ "client" ]; authorized_party = None; expires_at = now () +. 600.; not_before = None;
        issued_at = None; nonce = Some state.nonce; email; email_verified = Some (email <> None); hosted_domain = Some "acme.test"; tenant = None; groups = [] }
    in
    Result.bind (subject code) (fun subject ->
        Result.map_error (fun e -> Login_rejected (Oidc.string_of_error e)) (Oidc.validate_claims oidc state (claims subject)))
  in
  let error = "/error" and success = "/home" in
  let app =
    Paw.seq
      [ paw a ();
        oauth_authorize_paw a oauth ~path:"/oauth" ~error ();
        oauth_callback_paw a oauth ~path:"/oauth/callback" ~success ~error ~exchange:oauth_facts ();
        oauth_callback_popup_paw a oauth ~path:"/oauth/popup" ~exchange:oauth_facts ();
        oidc_authorize_paw a oidc ~path:"/oidc" ~error ();
        oidc_callback_paw a oidc ~path:"/oidc/callback" ~success ~error ~exchange:oidc_facts () ]
  in
  let ask browser ?(query = "") from = Option.get (query_param_ (Option.get (location_ (browser app from query))) "state") in
  let answer browser at ~state ~who = browser app at ("code=" ^ who ^ "&state=" ^ H.percent_encode state) in
  (ask, answer)

let%test_unit "the answer of a provider counts in the browser that has asked, and for whoever has asked [budget 250ms: many accounts]" =
  List.iter
    (fun (from, back) ->
      let a = test_accounts () in
      let ask, answer = providers_ a in
      let ada = Result.get_ok (create_user a ~username:"ada" ~password:"pw" ()) in
      let signed_in () = [ (a.cookie, snd (Result.get_ok (login_with_password a (By_id ada.id) ~password:"pw"))) ] in
      let keys () = List.filter (fun (l : Identity.link) -> Identity.kind l.key <> Identity.Password) (a.store.identities.Identity.list ~user_id:ada.id ()) in
      let check what holds = Hunt_unit.check (back ^ ": " ^ what) holds in
      let refused (r : H.response) = location_ r = Some "/error" || Hunt_unit.contains r.body {|{"error":|} in
      (* Eve asks, without an account or with one of her own, and Ada opens the address of the answer *)
      let eve = Result.get_ok (create_user a ~username:"eve" ~password:"pw" ()) in
      let eves = [ (a.cookie, snd (Result.get_ok (login_with_password a (By_id eve.id) ~password:"pw"))) ] in
      List.iter
        (fun cookies ->
          let state = ask (browser_ ~cookies ()) from in
          let opened = answer (browser_ ~cookies:(signed_in ()) ()) back ~state ~who:"eve" in
          check "Eve has no key to Ada's account" (refused opened && keys () = []);
          check "and nobody is signed in as Eve" (refused (answer (browser_ ()) back ~state ~who:"eve")))
        [ []; eves ];
      (* Ada asks for herself *)
      let browser = browser_ ~cookies:(signed_in ()) () in
      let first = ask browser from in
      let second = ask browser from in
      ignore (logout_other_clients a ada.id);
      check "who is signed out meanwhile adds no key" (refused (answer browser back ~state:first ~who:"ada") && keys () = []);
      let browser = browser_ ~cookies:(signed_in ()) () in
      check "nor does the question of another browser" (refused (answer browser back ~state:second ~who:"ada") && keys () = []);
      let state = ask browser from in
      check "her own answer is taken" (not (refused (answer browser back ~state ~who:"ada")) && List.length (keys ()) = 1);
      check "once" (refused (answer browser back ~state ~who:"ada")))
    [ ("/oauth", "/oauth/callback"); ("/oauth", "/oauth/popup"); ("/oidc", "/oidc/callback") ]

let%test_unit "the provider of a customer opens the accounts of its own people, and of nobody else" =
  let a = test_accounts () in
  let account email = (Result.get_ok (comes_by_ "google" a email)).user.id in
  let ada = account "ada@example.com" and bob = account "bob@acme.test" in
  let keys user_id = List.length (a.store.identities.Identity.list ~user_id ()) in
  let says ?domains who =
    let acme =
      Result.get_ok
        (Oidc.connection ~id:"acme" ~issuer:"https://idp.test" ~authorize_url:"https://idp.test/auth" ~client_id:"client"
           ~redirect_uri:"https://app.test/oidc/callback" ~org_id:"acme" ?domains ())
    in
    let ask, answer = providers_ ~oidc:acme a in
    let browser = browser_ () in
    location_ (answer browser "/oidc/callback" ~state:(ask browser "/oidc") ~who)
  in
  let before = keys ada in
  Hunt_unit.check "somebody else's" (says ~domains:[ "acme.test" ] "ada@example.com" = Some "/error");
  Hunt_unit.check "nor if nobody has said for whom it speaks" (says "ada@example.com" = Some "/error" && says "bob@acme.test" = Some "/error");
  Hunt_unit.check "nothing is added to it" (keys ada = before && keys bob = before);
  Hunt_unit.check "one of theirs" (says ~domains:[ "acme.test" ] "bob@acme.test" = Some "/home" && keys bob = before + 1)

let%test "after a sign-in with a provider one gets to an address of this site, and to no other" =
  let a = test_accounts () in
  let ask, answer = providers_ a in
  let gets_to wanted =
    let browser = browser_ () in
    let state = ask browser "/oauth" ~query:("redirect=" ^ H.percent_encode wanted) in
    location_ (answer browser "/oauth/callback" ~state ~who:"ada")
  in
  gets_to "/orders?open=1" = Some "/orders?open=1"
  && gets_to "https://evil.example/" = Some "/home"
  && gets_to "//evil.example/" = Some "/home"

let%test_unit "a browser keeps the last few of its questions" =
  let a = test_accounts () in
  let ask, answer = providers_ a in
  let browser = browser_ () in
  let states = List.init 6 (fun _ -> ask browser "/oauth") in
  let taken state = location_ (answer browser "/oauth/callback" ~state ~who:"ada") = Some "/home" in
  Hunt_unit.check_eq "which are taken" ~expected:[ false; true; true; true; true; true ] ~got:(List.map taken states)

let%test_unit "whoever is signed in and opens a link that was mailed to somebody else gives them no key" =
  let a = test_accounts () in
  let ada = Result.get_ok (create_user a ~username:"ada" ~password:"pw" ()) in
  let _, session = Result.get_ok (login_with_password a (By_id ada.id) ~password:"pw") in
  let mail = email_service a () in
  let link () = (Result.get_ok (Email.issue_login_link mail (Email.binding (Result.get_ok (Email.normalize "eve@example.com"))))).token in
  let app = Paw.seq [ paw a (); email_login_link_paw a ~allow_signup:true ~path:"/link" ~success:"/" ~error:"/error" () ] in
  let opened = browser_ ~cookies:[ (a.cookie, session) ] () app "/link" ("token=" ^ H.percent_encode (Challenge.token_to_string (link ()))) in
  Hunt_unit.check "it signs in whoever it was mailed to" (location_ opened = Some "/");
  let eve = Result.get_ok (login_with_email_link a mail (link ())) in
  Hunt_unit.check "who is somebody else" (eve.user.id <> ada.id && not eve.created)

let%test_unit "an answer over SAML is only looked at from the browser that has asked, where https lets that be said" =
  let store = memory_store () in
  let looks = ref 0 in
  let challenges = { store.challenges with find = (fun id -> incr looks; store.challenges.find id) } in
  let a = make ~secret:"accounts-test-secret" ~store:{ store with challenges } ~password_hasher:test_hasher () in
  let connection = saml_connection_ () in
  let app =
    Paw.seq
      [ saml_authorize_paw a connection ~path:"/saml" ~error:"/error" ();
        saml_callback_paw a connection ~trusted_keys:[] ~path:"/saml/acs" ~success:"/" ~error:"/error" () ]
  in
  let asked = Paw.run app (H.make_request ~scheme:"https" ~meth:H.GET ~path:"/saml" ()) in
  let cookie = Option.get (Paw.Headers.get asked.H.headers "set-cookie") in
  Hunt_unit.check "a cookie that comes along when another site posts a form" (Hunt_unit.contains cookie "SameSite=None" && Hunt_unit.contains cookie "Secure");
  let state = Option.get (query_param_ (Option.get (location_ asked)) "RelayState") in
  let looked_at scheme cookies =
    let headers = ("content-type", "application/x-www-form-urlencoded") :: List.map (fun c -> ("cookie", c)) cookies in
    looks := 0;
    ignore (Paw.run app (H.make_request ~scheme ~meth:H.POST ~path:"/saml/acs" ~headers ~body:("RelayState=" ^ H.percent_encode state ^ "&SAMLResponse=x") ()));
    !looks > 0
  in
  Hunt_unit.check "not from another one" (not (looked_at "https" []));
  Hunt_unit.check "from that one" (looked_at "https" [ cookie_kv_ cookie ]);
  Hunt_unit.check "there is no such cookie without https" (looked_at "http" [])

let%test "saml route helper rejects malformed ACS callback by redirecting to error" =
  let a = test_accounts () in
  let connection =
    match
      Saml.connection ~id:"corp" ~issuer:"https://idp.test" ~sso_url:"https://idp.test/sso"
        ~entity_id:"https://app.test/sp" ~acs_url:"https://app.test/saml/acs" ()
    with
    | Ok connection -> connection
    | Error e -> failwith (Saml.string_of_error e)
  in
  let app = saml_callback_paw a connection ~trusted_keys:[] ~path:"/saml/acs" ~success:"/" ~error:"/saml/error" () in
  let r = Paw.run app (post_form_ "/saml/acs" "RelayState=x&SAMLResponse=y") in
  r.H.status = 303 && location_ r = Some "/saml/error"

let%test "paw assigns auth_context from signed login cookie" =
  let a = test_accounts () in
  match create_user a ~username:"ada" ~password:"pw" () with
  | Error _ -> false
  | Ok u -> (
    match login_with_password a (By_username "ada") ~password:"pw" with
    | Error _ -> false
    | Ok (_, token) ->
      let c = paw a () (Conn.make (req_ ~headers:[ ("Cookie", a.cookie ^ "=" ^ token) ] "/")) in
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
      let c = paw a () (Conn.make (req_ ~headers:[ ("Cookie", a.cookie ^ "=" ^ token) ] "/")) in
      match (assurance c, Mfa.requirement Mfa.Single_factor, Mfa.requirement Mfa.Multi_factor) with
      | Some current, Ok single, Ok multi ->
        current.level = Mfa.Single_factor
        && Result.is_ok (Mfa.require single current)
        &&
        let blocked = require_assurance multi () c in
        (match Conn.resp blocked with Some r -> r.H.status = 403 | None -> false)
      | _ -> false)

let%test "set_assurance lets verified step-up satisfy a route guard" =
  let c = Conn.make (req_ "/settings") in
  let assurance = Mfa.assurance ~now:(fun () -> 1_000.) [ Mfa.Password; Mfa.Totp ] in
  match Mfa.requirement Mfa.Multi_factor with
  | Error _ -> false
  | Ok requirement ->
    let c = set_assurance c assurance in
    let c = require_assurance requirement () c in
    Conn.resp c = None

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
  let a = make ~secret:"accounts-test-secret" ~store:(memory_store ()) ~password_hasher:test_hasher ~policy () in
  let allowed = require_org a ~permission:"write" () (set_org_context (Conn.make (req_ "/admin")) ~membership:admin org) in
  let blocked = require_org a ~permission:"write" () (set_org_context (Conn.make (req_ "/admin")) ~membership:member org) in
  Conn.resp allowed = None && match Conn.resp blocked with Some r -> r.H.status = 403 | None -> false

let%test "can_in resolves global and org-scoped roles against the one policy" =
  let policy =
    Roles.policy
      [ Roles.role (Roles.Role.v_exn "support") [ Roles.Permission.v_exn "ticket.read" ];
        Roles.role (Roles.Role.v_exn "admin") [ Roles.Permission.v_exn "billing.write" ] ]
  in
  let a = make ~secret:"accounts-test-secret" ~store:(Store.minimongo ()) ~password_hasher:test_hasher ~policy () in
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

let%test "app-wide roles are typed, stored on users, and mapped from external strings" =
  let store = Store.minimongo () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:test_hasher () in
  match create_user a ~username:"ada" ~password:"pw" () with
  | Error _ -> false
  | Ok user -> (
    match set_roles_from_strings a ~actor:(Audit.User "admin") user.id [ "Admin"; "support"; "admin" ] with
    | Error _ -> false
    | Ok updated ->
      Roles.role_names updated.roles = [ "admin"; "support" ]
      &&
      match (Store.users store).find_user_by_id user.id with
      | Ok (Some stored) ->
        let events = Audit.list ~target_user_id:user.id ~kind:Audit.Role_change (Store.audit store) in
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

let%test "role and permission guards deny by default and allow declared grants" =
  let admin_access = Roles.Permission.v_exn "admin.access" in
  (* the policy is declared as CODE and handed to make ONCE — guards read it, no per-call threading *)
  let policy = Roles.policy [ Roles.role Roles.Role.admin [ admin_access ] ] in
  let a = make ~secret:"accounts-test-secret" ~store:(memory_store ()) ~password_hasher:test_hasher ~policy () in
  match create_user a ~username:"ada" ~password:"pw" () with
  | Error _ -> false
  | Ok user -> (
    match login_with_password a (By_username "ada") ~password:"pw" with
    | Error _ -> false
    | Ok (_, token) ->
      let authenticated = Conn.make (req_ ~headers:[ ("Cookie", a.cookie ^ "=" ^ token) ] "/admin") |> paw a () in
      let denied = require_permission a admin_access () authenticated in
      let anonymous = require_role a Roles.Role.admin () (Conn.make (req_ "/admin")) in
      let allowed =
        match grant_role a user.id Roles.Role.admin with
        | Error _ -> denied
        | Ok _ ->
          Conn.make (req_ ~headers:[ ("Cookie", a.cookie ^ "=" ^ token) ] "/admin")
          |> paw a ()
          |> require_permission a admin_access ()
      in
      (match (Conn.resp denied, Conn.resp anonymous, Conn.resp allowed) with
      (* signed in without the grant: 403; anonymous: 401 (sign in first) — both status-only, brandable *)
      | Some denied, Some anonymous, None -> denied.H.status = 403 && anonymous.H.status = 401 && denied.H.body = ""
        && Paw.Headers.get denied.H.headers "content-type" = None
      | _ -> false))

let%test "require_user returns 401 for anonymous requests" =
  let c = require_user () (Conn.make (req_ "/private")) in
  match Conn.resp c with Some r -> r.H.status = 401 | None -> false

let%test "logout clears same-request user_id" =
  let a = test_accounts () in
  match create_user a ~username:"ada" ~password:"pw" () with
  | Error _ -> false
  | Ok _ -> (
    match login_with_password a (By_username "ada") ~password:"pw" with
    | Error _ -> false
    | Ok (_, token) ->
      let c = paw a () (Conn.make (req_ ~headers:[ ("Cookie", a.cookie ^ "=" ^ token) ] "/")) in
      let c = logout a c in
      user_id c = None && auth_context c = None)

let%test "epoch validation rejects old tokens when enabled" =
  let store = memory_store () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:test_hasher ~validate_every_request:true () in
  match create_user a ~username:"ada" ~password:"pw" () with
  | Error _ -> false
  | Ok u -> (
    match login_with_password a (By_username "ada") ~password:"pw" with
    | Error _ -> false
    | Ok (_, token) ->
      let _ = logout_other_clients a u.id in
      verify_token a token = Error Invalid_token)

let%test "password login emits success and failure audit events" =
  let store = Store.minimongo () in
  let a = make ~secret:"accounts-test-secret" ~store ~password_hasher:test_hasher () in
  match create_user a ~username:"ada" ~password:"pw" () with
  | Error _ -> false
  | Ok user ->
    let _ = login_with_password a (By_username "ada") ~password:"bad" in
    let _ = login_with_password a (By_username "ada") ~password:"pw" in
    let events = Audit.list (Store.audit store) in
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
