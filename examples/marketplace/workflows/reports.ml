(* Reports — the trust valve. Anyone may flag a LIVE listing (a guest too: scams are spotted by readers,
   not by accounts); the report joins new listings in the moderation queue. A moderator resolves it one
   of two ways: dismiss (the listing stays) or take the listing down (through the state machine, with
   the reason emailed). One open report per listing and reporter is enough — a repeat is absorbed. *)

exception Not_reportable

let[@workflow] file ((slug : string), (reason : Report.reason), (detail : string), (reporter : string)) : Report.t =
  match Listing.find_one Listing.([%q slug = slug]) with
  | Some ({ status = Published; _ } as l) -> (
    let lid = l.id in
    let open_ = Report.where Report.([%q listing = lid && resolved = false]) in
    match List.find_opt (fun (r : Report.t) -> reporter <> "" && r.reporter = reporter) open_ with
    | Some r -> r
    | None ->
      Report.create
        { id = ""; listing = l.id; reason; detail; reporter; created_at = Fennec_pulse_app.Schedule.now ();
          resolved = false; resolution = "" })
  | _ -> raise Not_reportable

let resolve_all lid ~resolution =
  Report.where Report.([%q listing = lid && resolved = false])
  |> List.iter (fun (r : Report.t) -> ignore (Report.save { r with resolved = true; resolution }))

(* keep the listing up; every open report on it is closed *)
let[@workflow] dismiss ((uid : string), (listing : string)) : unit =
  if not (Access.can uid Access.moderate) then raise (Transitions.Forbidden Transitions.Take_down);
  resolve_all listing ~resolution:("dismissed by " ^ Access.label_of uid)

(* take the listing down (the state machine checks the moderator and demands a reason); its reports close *)
let[@workflow] take_down ((uid : string), (listing : string), (reason : string)) : Listing.t =
  let l = Transitions.move (Transitions.User uid, listing, Transitions.Take_down, reason) in
  resolve_all listing ~resolution:("taken down by " ^ Access.label_of uid);
  l

(* the open reports on one listing, oldest first *)
let open_on listing = Report.where ~sort:Report.([%sort created_at asc]) Report.([%q listing = listing && resolved = false])

(* the reported live listings, each with its open reports, the longest-waiting first — the queue's second half *)
let queue () =
  let reports = Report.where ~sort:Report.([%sort created_at asc]) Report.([%q resolved = false]) in
  let ids = List.sort_uniq compare (List.map (fun (r : Report.t) -> r.listing) reports) in
  ids
  |> List.filter_map (fun lid ->
         match Listing.find_one Listing.([%q id = lid]) with
         | Some l -> Some (l, List.filter (fun (r : Report.t) -> r.listing = lid) reports)
         | None -> None)
  |> List.sort (fun (_, a) (_, b) -> compare (List.hd a : Report.t).created_at (List.hd b : Report.t).created_at)
