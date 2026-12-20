(* A pack's whole life on the embedded engine (burrow — what `fennec dev` and a single-box deploy run),
   with TIME AS AN ARGUMENT for the digest: the cron job is driven through Schedule.run_due at a chosen
   Monday morning. [PB_TEST_URL=:memory:] runs the same story in memory. *)

let dir = Filename.concat (Filename.get_temp_dir_name ()) (Printf.sprintf "pb-packs-%d" (Unix.getpid ()))
let () = Unix.putenv "MONGO_URL" (Option.value (Sys.getenv_opt "PB_TEST_URL") ~default:("burrow://" ^ dir))
let () = Unix.putenv "FENNEC_ACCOUNTS_SECRET" "packboard-core-test-secret-0123456789"

module Pulse = Fennec_pulse_app
module Accounts = Fennec.Accounts
module Mail = Fennec.Mail

let check msg c = if c then Printf.printf "  ok: %s\n%!" msg else (Printf.printf "  FAIL: %s\n%!" msg; exit 1)
let raises f = match f () with _ -> None | exception e -> Some e
let hidden f = raises f = Some Scoped.Hidden

let contains hay needle =
  let n = String.length needle and h = String.length hay in
  let rec go i = i + n <= h && (String.sub hay i n = needle || go (i + 1)) in
  go 0

let day = 86_400.

(* 07:00 UTC on the first Monday at least a day after [t] — when the digest fires *)
let next_monday_7 t =
  let midnight = Float.of_int (int_of_float (t /. day)) *. day in
  let rec go d = let at = midnight +. (float_of_int d *. day) in if (Unix.gmtime at).tm_wday = 1 then at +. (7. *. 3600.) else go (d + 1) in
  go 2

let () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  Mirage_crypto_rng_unix.use_default ();
  Pulse.install ();
  Fennec_mongo_dynamic.boot ~sw ~net:(Eio.Stdenv.net env) ();
  Accounts.start ~config:{ Accounts.defaults with rbac = Some Access.policy } ();
  Accounts.boot ();
  Wiring.link ();
  let transport, sent = Mail.capture () in
  Mail.set_transport transport;
  let mails_to who = List.filter (fun (m : Mail.t) -> List.exists (fun a -> Mail.Address.email a = who) m.to_) (sent ()) in
  let acc = Accounts.current () in
  let person name =
    match Accounts.create_user acc ~username:name ~email:(name ^ "@dens.example") ~password:"open-sesame" () with
    | Ok u -> u.id
    | Error e -> failwith (Accounts.string_of_error e)
  in
  let sable = person "sable" and rumi = person "rumi" and kit = person "kit" and vex = person "vex" in
  (* the token in the newest invite mail to [who] — what the link carries *)
  let token_for who =
    match List.rev (mails_to who) with
    | m :: _ -> (
      let text = Option.value m.Mail.text ~default:"" in
      match String.split_on_char '\n' text |> List.find_opt (fun l -> contains l "/invite/") with
      | Some l -> let i = String.rindex l '/' in String.trim (String.sub l (i + 1) (String.length l - i - 1))
      | None -> "")
    | [] -> ""
  in

  print_endline "founding a pack";
  let pack, board = Packs.found (sable, "Sandstone Crew", "Vent works") in
  check "its id reads like its name" (String.length pack.id > 15 && String.sub pack.id 0 15 = "sandstone-crew-");
  check "it is an accounts org with its founder as alpha"
    (Accounts.find_org acc pack.id <> None && Scoped.role ~uid:sable pack.id = Some Mate.Alpha);
  check "the roster shows the founder" (List.map (fun (m : Mate.t) -> (m.handle, m.role)) (Team.roster pack.id) = [ ("sable", Mate.Alpha) ]);
  let columns = Column.where ~sort:Column.([%sort rank asc]) Column.([%q board = board.id]) in
  check "a blank name is refused in words"
    (raises (fun () -> Packs.found (sable, "   ", "x")) = Some (Packs.Invalid "Give the pack a name")
     && raises (fun () -> Boards.add_column (sable, board.id, "")) = Some (Boards.Invalid "Give the column a name"));
  check "the first board starts with the three columns" (List.map (fun (c : Column.t) -> c.name) columns = Boards.default_columns);
  check "the feed says the board was opened"
    (List.map (fun (a : Activity.t) -> (a.who, a.what)) (Activity.where Activity.([%q board = board.id])) = [ ("sable", "opened the board") ]);
  check "free packs get one board, refused in the plan's own words"
    (raises (fun () -> Boards.open_board (sable, pack.id, "Second")) = Some (Boards.Limit Plan.board_limit_reached));
  let other, other_board = Packs.found (vex, "Dune Diggers", "Ridge") in
  check "a second founder gets their own pack" (other.id <> pack.id && Scoped.role ~uid:vex pack.id = None);

  print_endline "inviting";
  let _ = Team.invite (sable, pack.id, "Rumi@Dens.example", Builder) in
  let first = token_for "rumi@dens.example" in
  let _ = Team.invite (sable, pack.id, "rumi@dens.example", Builder) in
  let link = token_for "rumi@dens.example" in
  check "a resend mails a fresh link" (first <> "" && link <> "" && first <> link && List.length (mails_to "rumi@dens.example") = 2);
  check "…and keeps ONE pending invite" (List.length (Team.pending pack.id) = 1);
  check "the old link is dead" (raises (fun () -> Team.accept (rumi, first)) = Some Team.Invite_gone);
  check "the invite names the pack, the inviter and the role"
    (match List.rev (mails_to "rumi@dens.example") with
     | m :: _ -> m.subject = "sable invited you to Sandstone Crew on Packboard" && contains (Option.value m.text ~default:"") "as a builder"
     | [] -> false);
  check "only the invited address can accept" (raises (fun () -> Team.accept (kit, link)) = Some (Team.Wrong_account "rumi@dens.example"));
  let _, m = Team.accept (rumi, link) in
  check "accepting joins with the invited role" (m.role = Builder && Scoped.role ~uid:rumi pack.id = Some Builder);
  check "a second click on the used link just lands them in the pack" ((snd (Team.accept (rumi, link))).id = m.id);
  check "…but nobody else can use it again" (raises (fun () -> Team.accept (kit, link)) = Some Team.Invite_gone);
  check "the pack's news says who joined"
    (List.exists (fun (a : Activity.t) -> a.who = "rumi" && a.what = "joined as builder") (Activity.where Activity.([%q pack = pack.id])));
  check "a member can't be invited again" (raises (fun () -> Team.invite (sable, pack.id, "rumi@dens.example", Scout)) = Some (Team.Invalid "They're already in the pack"));
  check "a builder can't invite" (raises (fun () -> Team.invite (rumi, pack.id, "x@dens.example", Scout)) = Some (Scoped.Denied (Scoped.denial Access.manage)));
  let _ = Team.invite (sable, pack.id, "kit@dens.example", Scout) in
  let _, _ = Team.accept (kit, token_for "kit@dens.example") in
  let _ = Team.invite (sable, pack.id, "a@dens.example", Scout) in
  let _ = Team.invite (sable, pack.id, "b@dens.example", Scout) in
  check "pending invites hold seats: 3 members + 2 pending is a full free pack"
    (raises (fun () -> Team.invite (sable, pack.id, "c@dens.example", Scout)) = Some (Team.Limit Plan.member_limit_reached));
  let a_invite = List.find (fun (i : Accounts.Org.invite) -> i.email = "a@dens.example") (Team.pending pack.id) in
  Team.revoke (sable, pack.id, a_invite.id);
  check "revoking frees the seat" (Result.is_ok (Result.map ignore (Ok (Team.invite (sable, pack.id, "c@dens.example", Scout)))));
  check "another pack's alpha can't revoke here" (hidden (fun () -> Team.revoke (vex, pack.id, a_invite.id)));

  print_endline "tenancy — another pack's member reaches nothing";
  let dig = List.hd columns and done_ = List.nth columns 2 in
  let c1, _ = Cards.add_card (sable, dig.id, "Dig the vent") in
  check "vex can't add a card to our column" (hidden (fun () -> Cards.add_card (vex, dig.id, "sneaky")));
  check "…nor move, edit or remove our card"
    (hidden (fun () -> Cards.move_card (vex, c1.id, done_.id, ""))
     && hidden (fun () -> Cards.edit_card (vex, c1.id, "x", "", "", ""))
     && hidden (fun () -> Cards.remove_card (vex, c1.id)));
  let ridge = List.hd (Column.where Column.([%q board = other_board.id])) in
  check "our card can't be moved onto their board, even by our own alpha" (hidden (fun () -> Cards.move_card (sable, c1.id, ridge.id, "")));
  check "vex can't open a board, add a column or rename us"
    (hidden (fun () -> Boards.open_board (vex, pack.id, "x")) && hidden (fun () -> Boards.add_column (vex, board.id, "x"))
     && hidden (fun () -> Packs.rename (vex, pack.id, "Ours now")));
  check "…nor touch our members" (hidden (fun () -> Team.set_role (vex, pack.id, rumi, Scout)) && hidden (fun () -> Team.remove (vex, pack.id, rumi)));
  check "…nor delete us" (hidden (fun () -> Packs.delete (vex, pack.id, "Sandstone Crew")));
  check "a scout looks but doesn't build" (raises (fun () -> Cards.add_card (kit, dig.id, "x")) = Some (Scoped.Denied (Scoped.denial Access.build)));

  print_endline "cards";
  let c2, _ = Cards.add_card (rumi, dig.id, "Line the walls") in
  let c3, _ = Cards.add_card (rumi, dig.id, "Air the den") in
  let order col = List.map (fun (c : Card.t) -> c.title) (Card.where ~sort:Card.([%sort rank asc]) Card.([%q column = col])) in
  check "new cards go to the end" (order dig.id = [ "Dig the vent"; "Line the walls"; "Air the den" ]);
  let _ = Cards.move_card (rumi, c3.id, dig.id, c1.id) in
  check "a card moves above another" (order dig.id = [ "Air the den"; "Dig the vent"; "Line the walls" ]);
  let _ = Cards.move_card (rumi, c1.id, done_.id, "") in
  check "a card moves to another column" (order done_.id = [ "Dig the vent" ] && order dig.id = [ "Air the den"; "Line the walls" ]);
  check "the feed says where it went" (List.exists (fun (a : Activity.t) -> a.what = "moved “Dig the vent” to Done") (Activity.where Activity.([%q board = board.id])));
  let before = List.length (Activity.where Activity.([%q board = board.id])) in
  let _ = Cards.move_card (rumi, c2.id, dig.id, c3.id) in
  check "re-ordering within a column is not news" (List.length (Activity.where Activity.([%q board = board.id])) = before);
  (* squeeze ONE gap until it must be re-spaced: the bottom card goes between the top two, sixty times —
     each move halves the same gap, so the column is re-spaced on the way and the order stays exact *)
  let c4, _ = Cards.add_card (rumi, dig.id, "Fetch water") in
  let start = order dig.id in
  let respaced = ref false and last_gap = ref infinity in
  for _ = 1 to 60 do
    match Card.where ~sort:Card.([%sort rank asc]) Card.([%q column = dig.id]) with
    | [ _; second; third ] -> (
      ignore (Cards.move_card (rumi, third.id, dig.id, second.id));
      match Card.where ~sort:Card.([%sort rank asc]) Card.([%q column = dig.id]) with
      | first :: second :: _ ->
        let gap = second.rank -. first.rank in
        (* a gap halved down to nothing springs back wide: the column was re-spaced *)
        if !last_gap < 1e-3 && gap >= 1. then respaced := true;
        last_gap := gap
      | _ -> ())
    | _ -> ()
  done;
  ignore c4;
  check "sixty moves into one gap re-space the column, and the order is exact" (!respaced && order dig.id = start);
  check "…and every rank is distinct" (let r = List.map (fun (c : Card.t) -> c.rank) (Card.where Card.([%q column = dig.id])) in List.length (List.sort_uniq compare r) = 3);
  check "a card needs a title" (raises (fun () -> Cards.add_card (rumi, dig.id, " ")) = Some (Cards.Invalid "Give the card a name"));
  check "only a packmate can take a card" (raises (fun () -> Cards.edit_card (rumi, c1.id, "Dig the vent", "", vex, "")) = Some (Cards.Invalid "Only a packmate can take a card"));
  check "a due date is a day" (raises (fun () -> Cards.edit_card (rumi, c1.id, "Dig the vent", "", "", "soon")) = Some (Cards.Invalid "A due date is a day, like 2026-12-24"));
  let _ = Cards.edit_card (rumi, c2.id, "Line the walls", "", kit, Digest.day_of (Unix.gettimeofday () +. day)) in
  check "the feed says who got it and when it's due"
    (let whats = List.map (fun (a : Activity.t) -> a.what) (Activity.where Activity.([%q board = board.id])) in
     List.mem "gave “Line the walls” to kit" whats && List.exists (fun w -> contains w "set “Line the walls” due") whats);

  print_endline "roles";
  check "the last alpha can't step down" (raises (fun () -> Team.set_role (sable, pack.id, sable, Builder)) = Some Team.Last_alpha);
  check "…nor leave" (raises (fun () -> Team.remove (sable, pack.id, sable)) = Some Team.Last_alpha);
  let _ = Team.set_role (sable, pack.id, rumi, Alpha) in
  check "a promotion reaches accounts and the roster alike" (Scoped.role ~uid:rumi pack.id = Some Alpha && (Option.get (Team.mate pack.id rumi)).role = Alpha);
  let _ = Team.set_role (rumi, pack.id, rumi, Builder) in
  check "with two alphas one can step down" (Scoped.role ~uid:rumi pack.id = Some Builder);
  let _ = Team.remove (sable, pack.id, kit) in
  check "a removed member is out everywhere" (Scoped.role ~uid:kit pack.id = None && Team.mate pack.id kit = None);
  check "…and their cards lose them" ((Cards.get c2.id).assignee = "");
  check "a removed member reaches nothing" (hidden (fun () -> Cards.add_card (kit, dig.id, "still here?")));

  print_endline "the plan";
  let _ = Packs.request_upgrade (sable, pack.id) in
  check "asking for Pro waits for the provider, with the free limits"
    ((Packs.get pack.id).plan = Awaiting_provider && raises (fun () -> Boards.open_board (sable, pack.id, "Second")) <> None);
  check "a builder can't ask for Pro" (raises (fun () -> Packs.request_upgrade (rumi, pack.id)) = Some (Scoped.Denied (Scoped.denial Access.manage)));
  let _ = Packs.confirm_pro pack.id in
  let second, _ = Boards.open_board (sable, pack.id, "Second burrow") in
  check "a pro pack opens as many boards as it likes" (second.pack = pack.id);

  print_endline "the Monday digest";
  let _ = Pulse.save Prefs.collection { Prefs.id = rumi; weekly_digest = false } in
  let monday = next_monday_7 (Unix.gettimeofday ()) in
  let before = List.length (mails_to "sable@dens.example") in
  Pulse.Schedule.run_due ~now:monday;
  let digest = List.filteri (fun i _ -> i >= before) (mails_to "sable@dens.example") in
  check "the alpha gets one digest" (List.length digest = 1);
  let body = Option.value (List.hd digest).text ~default:"" in
  check "it lists what moved, with the board" (contains body "rumi moved “Dig the vent” to Done (Vent works)");
  check "…and what's due" (contains body "Due this week" && contains body "Line the walls");
  check "a member who switched digests off gets none"
    (List.for_all (fun (m : Mail.t) -> not (contains m.subject "digest")) (mails_to "rumi@dens.example"));
  check "the other pack's news stays out of ours" (not (contains body "Ridge"));
  let vex_digest = List.filter (fun (m : Mail.t) -> contains m.subject "digest") (mails_to "vex@dens.example") in
  check "a pack gets its own digest" (List.length vex_digest = 1);
  Pulse.Schedule.run_due ~now:(monday +. (7. *. day));
  check "a quiet week sends nothing" (List.length (List.filter (fun (m : Mail.t) -> contains m.subject "digest") (mails_to "sable@dens.example")) = 1);

  print_endline "the danger zone";
  let invite_left = token_for "c@dens.example" in
  check "a typo in the name deletes nothing" (raises (fun () -> Packs.delete (sable, pack.id, "Sandstone crew")) = Some Packs.Name_mismatch && Packs.find pack.id <> None);
  check "a builder can't delete the pack" (raises (fun () -> Packs.delete (rumi, pack.id, "Sandstone Crew")) = Some (Scoped.Denied (Scoped.denial Access.manage)));
  let _ = Packs.delete (sable, pack.id, "Sandstone Crew") in
  let none def where = Pulse.count def ~where () = 0 in
  check "every card, column, board, line of activity and roster row is gone"
    (none Card.collection Card.([%q pack = pack.id]) && none Column.collection Column.([%q pack = pack.id])
     && none Board.collection Board.([%q pack = pack.id]) && none Activity.collection Activity.([%q pack = pack.id])
     && none Mate.collection Mate.([%q pack = pack.id]) && Packs.find pack.id = None);
  check "the accounts org, its memberships and its invites are gone"
    (Accounts.find_org acc pack.id = None && Accounts.org_members acc pack.id = [] && Scoped.role ~uid:sable pack.id = None);
  check "a pending invite link is dead" (Accounts.find_org_invite acc invite_left = None);
  check "the audit log says who deleted it"
    (List.exists
       (fun (e : Accounts.Audit.event) -> e.org_id = Some pack.id && e.actor = Accounts.Audit.User sable && List.mem ("action", "delete_org") e.metadata)
       (Accounts.audit_log acc ~org_id:pack.id ()));
  check "the other pack is untouched" (Packs.find other.id <> None && Scoped.role ~uid:vex other.id = Some Alpha);
  print_endline "packs: OK"
