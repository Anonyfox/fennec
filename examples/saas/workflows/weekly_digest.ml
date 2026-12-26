(* The loop-closer: a Monday-morning digest per pack — what moved since the last one, and what is due in
   the coming week. Nobody loves an empty digest, so a pack where nothing happened gets none. One email per
   member (their own name on it), skipping anyone who switched digests off on their profile. Each pack is
   its own workflow — its bookmark and its emails commit together — so a failure in one pack never
   re-sends another's. *)

module Pulse = Fennec.Pulse

(* a calendar day, "YYYY-MM-DD", in UTC — what a card's [due] is compared to *)
let day_of = Fur.Time.date

let%test "days are UTC calendar days" = day_of 0. = "1970-01-01" && day_of 1_766_275_200. = "2025-12-21"

let wants_digest uid = match Prefs.find_one Prefs.([%q id = uid]) with Some p -> p.weekly_digest | None -> true

let board_name id = match Board.find_one Board.([%q id = id]) with Some b -> b.name | None -> ""

(* "sable moved “Dig the vent” to Done (Vent works)" *)
let news_line (a : Activity.t) =
  match board_name a.board with "" -> a.who ^ " " ^ a.what | b -> Printf.sprintf "%s %s (%s)" a.who a.what b

let due_line ~today (c : Card.t) =
  let who = if c.assignee = "" then "nobody yet" else Access.handle_of c.assignee in
  Printf.sprintf "%s — %s%s, %s" c.title c.due (if c.due < today then " (overdue)" else "") who

type digest = { pack : Pack.t; news : string list; due : string list; to_ : (string * string) list }

let[@workflow] digest_pack (pack : string) (now : float) : digest option =
  let p = Packs.get pack in
  let since = p.digest_at in
  let news = Activity.where ~sort:Activity.([%sort at asc]) Activity.([%q pack = pack && at > since && at <= now]) in
  ignore (Pack.save { p with digest_at = now });
  if news = [] then None
  else
    let today = day_of now and horizon = day_of (now +. Fur.Time.days 7) in
    let due =
      Card.where ~sort:Card.([%sort due asc]) Card.([%q pack = pack && due <> "" && due <= horizon])
      |> List.map (due_line ~today)
    in
    let to_ =
      Team.roster pack
      |> List.filter (fun (m : Mate.t) -> wants_digest m.user)
      |> List.filter_map (fun (m : Mate.t) -> match Access.email_of m.user with "" -> None | e -> Some (e, m.handle))
    in
    Some { pack = p; news = List.map news_line news; due; to_ }

let[@after digest_pack] send = function
  | None -> ()
  | Some d -> List.iter (fun (to_, handle) -> Monday_digest.send_to (Fennec.Mail.Address.v ~name:handle to_) ~pack:d.pack ~handle ~news:d.news ~due:d.due) d.to_

let[@cron "0 7 * * 1"] weekly_digest () =
  let now = Pulse.Schedule.now () in
  List.iter (fun (p : Pack.t) -> ignore (digest_pack p.id now)) (Pulse.all Pack.collection)
