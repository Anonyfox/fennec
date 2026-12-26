(* Packs — the tenant's life: founding one (the onboarding's first step: the pack, its alpha, its first
   board), renaming it, asking for Pro, and the danger zone. The pack's id is its accounts organization's
   id, so membership, roles and invites (team.ml) hang off the same key. *)

module Accounts = Fennec.Accounts
module Pulse = Fennec.Pulse

exception Name_mismatch
let named ~what s = match Names.check ~what s with Ok s -> s | Error why -> Fennec.invalid ~field:"name" why

let now () = Pulse.Schedule.now ()

(* "Sandstone Crew!" → "sandstone-crew" — the readable half of a pack's id; a random tail makes it unique *)
let slugify name =
  let b = Buffer.create 24 in
  String.iter
    (fun c ->
      match Char.lowercase_ascii c with
      | ('a' .. 'z' | '0' .. '9') as c -> Buffer.add_char b c
      | _ -> if Buffer.length b > 0 && Buffer.nth b (Buffer.length b - 1) <> '-' then Buffer.add_char b '-')
    name;
  let s = Buffer.contents b in
  let s = if String.length s > 24 then String.sub s 0 24 else s in
  let s = if String.length s > 0 && s.[String.length s - 1] = '-' then String.sub s 0 (String.length s - 1) else s in
  if s = "" then "pack" else s

let%test "a pack's id reads like its name and is a valid org id" =
  slugify "Sandstone Crew!" = "sandstone-crew" && slugify "  --  " = "pack"
  && slugify "Über Den & Co." = "ber-den-co"
  && String.length (slugify (String.make 80 'a')) = 24

let fresh_id name = slugify name ^ "-" ^ String.lowercase_ascii (Pulse.Random.id ~n:5 ())

let ok_or_fail = function Ok x -> x | Error e -> failwith (Accounts.string_of_error e)

(* found a pack: the org, its first member as alpha, the pack record and the roster row — and the first
   board, so the founder lands on something to use, not a blank screen *)
let[@workflow] found (uid : string) (name : string) (first_board : string) : Pack.t * Board.t =
  let acc = Accounts.current () in
  let name = named ~what:"pack" name in
  let first_board = Boards.named ~field:"first_board" ~what:"board" first_board in
  let id = fresh_id name in
  let pack = Pack.create { id; name; plan = Free; created_at = now (); digest_at = now () } in
  ignore (ok_or_fail (Accounts.create_org acc ~id ~name:pack.name ()));
  ignore (ok_or_fail (Accounts.add_org_member acc ~role:(Access.role_name Alpha) ~org_id:id ~user_id:uid ()));
  ignore (Mate.create { id = ""; pack = id; user = uid; handle = Access.handle_of uid; role = Alpha; joined_at = now () });
  let board, _ = Boards.open_board uid id first_board in
  (pack, board)

let find id = Pack.find_one Pack.([%q id = id])
let get id = match find id with Some p -> p | None -> Fennec.not_found ()

let[@workflow] rename (uid : string) (pack : string) (name : string) : Pack.t =
  ignore (Scoped.require ~uid pack Access.manage);
  let name = named ~what:"pack" name in
  let p = Pack.save { (get pack) with name } in
  let acc = Accounts.current () in
  (match Accounts.find_org acc pack with
   | Some o -> ignore (ok_or_fail (Accounts.create_org acc ~status:o.status ~domains:o.domains ~policy:o.policy ~id:pack ~name:p.name ()))
   | None -> ());
  p

(* the alpha asks for Pro: the pack waits for the payment provider (billing.ml) — Free limits meanwhile *)
let[@workflow] request_upgrade (uid : string) (pack : string) : Pack.t =
  ignore (Scoped.require ~uid pack Access.manage);
  match get pack with
  | { plan = Free; _ } as p -> Pack.save { p with plan = Awaiting_provider }
  | p -> p

(* the provider confirmed the payment (its signed webhook — billing.ml): the pack is Pro *)
let[@workflow] confirm_pro (pack : string) : Pack.t = Pack.save { (get pack) with plan = Pro }

(* The danger zone. The alpha types the pack's name to confirm; then EVERYTHING goes, in one transaction:
   cards, columns, boards, the activity, presence, the roster, the pack — and in accounts the org, its
   memberships and its invites (so no member can still open it and no invite link still joins it). The
   accounts audit log records who did it. *)
let[@workflow] delete (uid : string) (pack : string) (typed : string) : Pack.t =
  ignore (Scoped.require ~uid pack Access.manage);
  let p = get pack in
  if String.trim typed <> p.name then raise Name_mismatch;
  ignore (Pulse.remove Card.collection ~where:Card.([%q pack = pack]));
  ignore (Pulse.remove Column.collection ~where:Column.([%q pack = pack]));
  ignore (Pulse.remove Board.collection ~where:Board.([%q pack = pack]));
  ignore (Pulse.remove Activity.collection ~where:Activity.([%q pack = pack]));
  ignore (Pulse.remove Presence.collection ~where:Presence.([%q pack = pack]));
  ignore (Pulse.remove Mate.collection ~where:Mate.([%q pack = pack]));
  ignore (Pulse.remove Pack.collection ~where:Pack.([%q id = pack]));
  ok_or_fail (Accounts.delete_org (Accounts.current ()) ~actor:(Accounts.Audit.User uid) pack);
  p

(* the packs a person belongs to, by name — the switcher in the tool's top bar *)
let of_user uid =
  Accounts.user_orgs (Accounts.current ()) uid
  |> List.filter_map (fun (m : Accounts.Org.membership) -> find m.org_id)
  |> List.sort (fun (a : Pack.t) b -> compare (String.lowercase_ascii a.name) (String.lowercase_ascii b.name))
