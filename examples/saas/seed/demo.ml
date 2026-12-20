(* The demo packs (development only — see the dune file). Local throwaway accounts, all with the password
   "open-sesame":

     sable — alpha of Sandstone Crew (members, plan, settings, the danger zone)
     rumi  — builder in Sandstone Crew (moves the cards)
     kit   — scout in Sandstone Crew (watches)
     vex   — alpha of Dune Diggers, another pack: the tenancy demo — vex sees nothing of Sandstone Crew

   Sandstone Crew has a board with work in every column, some of it due this week. Seeded once, when there
   are no packs yet (the dev database is durable). Built through the same workflows the app runs, so the
   seed is also a smoke test of them — rumi and kit join through real invites. *)

module Accounts = Fennec.Accounts

let password = "open-sesame"

let account username =
  let acc = Accounts.current () in
  match Accounts.create_user acc ~username ~email:(username ^ "@dens.example") ~password () with
  | Ok u -> u.id
  | Error _ -> ( match Accounts.find_user acc (Accounts.By_username username) with Ok (Some u) -> u.id | _ -> "")

let join ~alpha ~pack uid role =
  let sent = Team.invite (alpha, pack, uid |> Access.email_of, role) in
  ignore (Team.accept (uid, sent.token))

let seed () =
  if Pack.count [] = 0 then begin
    let sable = account "sable" and rumi = account "rumi" and kit = account "kit" and vex = account "vex" in
    let crew, board = Packs.found (sable, "Sandstone Crew", "Vent works") in
    join ~alpha:sable ~pack:crew.id rumi Builder;
    join ~alpha:sable ~pack:crew.id kit Scout;
    let cols = Column.where ~sort:Column.([%sort rank asc]) Column.([%q board = board.id]) in
    let col i = (List.nth cols i).Column.id in
    let day n = Card.day_of (Unix.gettimeofday () +. (float_of_int n *. 86_400.)) in
    let card who i title ?(assignee = "") ?(due = "") () =
      let c, _ = Cards.add_card (who, col i, title) in
      if assignee <> "" || due <> "" then ignore (Cards.edit_card (who, c.id, title, "", assignee, due))
    in
    card sable 0 "Survey the north slope" ~due:(day 2) ();
    card rumi 0 "Order lantern oil" ();
    card sable 0 "Second exit for the east den" ~assignee:rumi ~due:(day 5) ();
    card rumi 1 "Dig the main vent" ~assignee:rumi ~due:(day 1) ();
    card rumi 1 "Line the nursery walls" ~assignee:sable ();
    card sable 2 "Clear the old tunnel" ();
    card rumi 2 "Fetch the shoring poles" ~assignee:rumi ();
    ignore (Packs.found (vex, "Dune Diggers", "Ridge den"))
  end
