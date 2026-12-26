(* The stale-deal nudge: every morning at 07:00 UTC, each owner whose open deals have gone untouched for
   14 days gets ONE email listing them — at most one a day, since the job runs daily, and never twice for
   the same silence: each nudged deal is stamped [nudged_at], and a deal is only nudged about again once a
   touch (a note, a stage move) has made it fresh and it has gone quiet anew (Deal.wants_nudge). Each owner
   is their own workflow — the stamps, the timeline lines and the mail commit together — so a failure for
   one owner never re-sends another's. *)

module Pulse = Fennec.Pulse

type nudge = { owner : string; deals : Deal.t list; now : float }

let%test "stale means open, quiet 14 days, and not nudged since it went quiet" =
  let d : Deal.t =
    { id = "d"; den = "x"; den_name = "X"; title = "T"; stage = Offer; value = 1; owner = "o"; owner_handle = "o";
      touched_at = 0.; nudged_at = 0.; created_at = 0. }
  in
  let day = Fur.Time.days 1 in
  (not (Deal.wants_nudge ~now:(13. *. day) d))
  && Deal.wants_nudge ~now:(15. *. day) { d with touched_at = 1. }
  && (not (Deal.wants_nudge ~now:(15. *. day) { d with touched_at = 1.; nudged_at = 14.5 *. day }))
  && (not (Deal.wants_nudge ~now:(15. *. day) { d with stage = Won; touched_at = 1. }))
  && Deal.coins 1234567 = "1,234,567" && Deal.coins 0 = "0"

let[@workflow] nudge_owner (owner : string) (now : float) : nudge option =
  match List.filter (Deal.wants_nudge ~now) (Deal.where Deal.([%q owner = owner])) with
  | [] -> None
  | due ->
    let deals = List.map (fun (d : Deal.t) -> Deal.save { d with nudged_at = now }) due in
    Some { owner; deals = List.sort (fun (a : Deal.t) b -> compare a.touched_at b.touched_at) deals; now }

let[@after nudge_owner] tell = function
  | None -> ()
  | Some n ->
    let handle = Access.handle_of n.owner in
    (match Fennec.Accounts.find_user (Fennec.Accounts.current ()) (Fennec.Accounts.By_id n.owner) with
     | Ok (Some { emails = e :: _; _ }) -> Gone_quiet.send_to (Fennec.Mail.Address.v ~name:handle e.address) ~handle ~now:n.now ~deals:n.deals
     | _ -> ());
    List.iter
      (fun (d : Deal.t) ->
        Timeline.write ~den:d.den ~who:"Burrowbook" Nudge
          (Printf.sprintf "nudged %s: %s has been quiet %d days" handle (Timeline.quoted d.title) (Deal.days_quiet ~now:n.now d)))
      n.deals

let[@cron "0 7 * * *"] morning () =
  let now = Pulse.Schedule.now () in
  List.iter (fun (s : Staff.t) -> ignore (nudge_owner s.id now)) (Staffing.owners ())
