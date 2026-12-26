(* The pack's people. Membership, roles and invites are accounts' (the authority every guard reads); the
   roster ([Mate]) is the tool's published view of them. Every change here writes BOTH, in one
   transaction, so the two can never disagree.

   Invites are single-use links with an expiry (accounts stores only their hash). Inviting an address that
   already has a pending invite RESENDS it — same row, a fresh link, the old one dead. Accepting works
   three ways (apps/door/invite/token_.mlx): signed in as the invited address, signed out with an account (sign
   in, then accept), or brand new (sign up with that address, then accept). *)

module Accounts = Fennec.Accounts
module Pulse = Fennec.Pulse


(* a pack always has someone who can run it *)
let last_alpha () = Fennec.forbidden "The pack needs an alpha — make someone else alpha first"
exception Invite_gone  (* never issued, already used, withdrawn, or its pack is gone *)
exception Invite_expired
exception Wrong_account of string  (* the address the invite is for *)

let now () = Pulse.Schedule.now ()
let ok_or_fail = function Ok x -> x | Error e -> failwith (Accounts.string_of_error e)
let invite_ttl = 7. *. 86_400.

let normalize_email e = String.lowercase_ascii (String.trim e)

(* a plausible address — the invite email is the real proof *)
let plausible_email e =
  match String.split_on_char '@' e with
  | [ local; domain ] ->
    local <> "" && String.length e <= 254 && String.contains domain '.' && domain.[0] <> '.'
    && domain.[String.length domain - 1] <> '.' && not (String.exists (fun c -> c = ' ' || c = ',' || c = '<') e)
  | _ -> false

let%test "an address is plausible or it isn't" =
  plausible_email "kit@dens.example" && (not (plausible_email "kit")) && (not (plausible_email "kit@dens"))
  && (not (plausible_email "a b@dens.example")) && not (plausible_email "kit@.example")

let roster pack = Mate.where ~sort:Mate.([%sort joined_at asc]) Mate.([%q pack = pack])
let mate pack user = Mate.find_one Mate.([%q pack = pack && user = user])
let alphas pack = List.filter (fun (m : Mate.t) -> m.role = Alpha) (roster pack)
let pending pack = Accounts.org_invites (Accounts.current ()) ~now pack

type sent = { pack : Pack.t; email : string; role : Mate.role; token : string; by : string }

let[@workflow] invite (uid : string) (pack : string) (email : string) (role : Mate.role) : sent =
  ignore (Scoped.require ~uid pack Access.manage);
  let email = normalize_email email in
  if not (plausible_email email) then Fennec.invalid ~field:"email" "That doesn't look like an email address";
  if List.exists (fun (m : Mate.t) -> Access.email_of m.user = email) (roster pack) then
    Fennec.invalid ~field:"email" "They're already in the pack";
  let p = Packs.get pack in
  (* a resend reuses its own seat *)
  let others = List.filter (fun (i : Accounts.Org.invite) -> i.email <> email) (pending pack) in
  (match Plan.can_invite p ~members:(List.length (roster pack)) ~pending:(List.length others) with
   | Ok () -> ()
   | Error why -> Fennec.forbidden why);
  let issued =
    ok_or_fail
      (Accounts.issue_org_invite (Accounts.current ()) ~now ~actor:(Accounts.Audit.User uid) ~ttl:invite_ttl ~org_id:pack
         ~email ~role:(Access.role_name role) ())
  in
  { pack = p; email; role; token = issued.token; by = Access.handle_of uid }

let[@after invite] mail_invite (s : sent) = Invitation.send_to (Fennec.Mail.Address.v s.email) ~pack:s.pack.name ~by:s.by ~role:s.role ~token:s.token

(* join the pack an invite link opens, as [uid] — who must be the invited address. A second click on a
   used link by someone already in the pack just lands them there. *)
let[@workflow] accept (uid : string) (token : string) : Pack.t * Mate.t =
  let acc = Accounts.current () in
  match Option.bind (Accounts.find_org_invite acc token) (fun (i : Accounts.Org.invite) -> Option.map (fun p -> (i, p)) (Packs.find i.org_id)) with
  | None -> raise Invite_gone
  | Some (invite, p) -> (
    match mate p.id uid with
    | Some m -> (p, m)
    | None -> (
      if invite.status = Accounts.Org.Invite_pending && invite.expires_at <= now () then raise Invite_expired;
      if not (Accounts.org_invite_open ~now invite) then raise Invite_gone;
      (match Plan.can_join p ~members:(List.length (roster p.id)) with Ok () -> () | Error why -> Fennec.forbidden why);
      match Accounts.accept_org_invite acc ~now token ~user_id:uid with
      | Error _ when Access.email_of uid <> invite.email -> raise (Wrong_account invite.email)
      | Error e -> failwith (Accounts.string_of_error e)
      | Ok membership ->
        let role = Option.value (Access.role_of_name membership.role) ~default:Mate.Scout in
        (p, Mate.create { id = ""; pack = p.id; user = uid; handle = Access.handle_of uid; role; joined_at = now () })))

let[@workflow] revoke (uid : string) (pack : string) (invite : string) : unit =
  ignore (Scoped.require ~uid pack Access.manage);
  if not (List.exists (fun (i : Accounts.Org.invite) -> i.id = invite) (pending pack)) then raise Invite_gone;
  ignore (ok_or_fail (Accounts.revoke_org_invite (Accounts.current ()) ~now ~actor:(Accounts.Audit.User uid) invite))

let[@workflow] set_role (uid : string) (pack : string) (target : string) (role : Mate.role) : Mate.t =
  ignore (Scoped.require ~uid pack Access.manage);
  match mate pack target with
  | None -> Fennec.not_found ()
  | Some m ->
    if m.role = Alpha && role <> Alpha && List.length (alphas pack) = 1 then last_alpha ();
    ignore
      (ok_or_fail
         (Accounts.set_org_member_role (Accounts.current ()) ~now ~actor:(Accounts.Audit.User uid) ~org_id:pack
            ~user_id:target (Access.role_name role)));
    Mate.save { m with role }

(* the alpha removes someone — or anyone leaves ([target] = themselves). The last alpha can't go: a pack
   always has someone who can run it (hand the role on, or delete the pack). Their cards lose their
   assignee, so the board never points at someone who isn't there. *)
let[@workflow] remove (uid : string) (pack : string) (target : string) : Mate.t =
  ignore (Scoped.require ~uid pack (if target = uid then Access.view else Access.manage));
  match mate pack target with
  | None -> Fennec.not_found ()
  | Some m ->
    if m.role = Alpha && List.length (alphas pack) = 1 then last_alpha ();
    ok_or_fail (Accounts.remove_org_member (Accounts.current ()) ~now ~actor:(Accounts.Audit.User uid) ~org_id:pack ~user_id:target ());
    ignore (Pulse.remove Mate.collection ~where:Mate.([%q id = m.id]));
    ignore (Pulse.remove Presence.collection ~where:Presence.([%q pack = pack && user = target]));
    List.iter
      (fun (c : Card.t) -> ignore (Card.save { c with assignee = "" }))
      (Card.where Card.([%q pack = pack && assignee = target]));
    m

(* a person renames themselves: the account's username, and every roster row and presence that shows it *)
let[@workflow] rename_self (uid : string) (handle : string) : unit =
  ignore (ok_or_fail (Accounts.set_username (Accounts.current ()) uid (Some handle)));
  List.iter (fun (m : Mate.t) -> ignore (Mate.save { m with handle })) (Mate.where Mate.([%q user = uid]));
  List.iter (fun (p : Presence.t) -> ignore (Presence.save { p with handle })) (Presence.where Presence.([%q user = uid]))
