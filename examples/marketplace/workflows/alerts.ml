(* Saved searches and their daily digest. Saving a search bookmarks its canonical query string; every
   morning (07:00 UTC) each seeker gets AT MOST ONE email listing what was published since their last
   digest, grouped by search — and none at all on a day with nothing new. The "at most one a day" holds
   even if the job ran twice (a second replica, a manual re-run): a seeker mailed within the last 20 hours
   is skipped. *)

exception Too_many_searches

let max_per_seeker = 10

let[@workflow] save (uid : string) (s : Finder.t) : Saved_search.t =
  let query = Finder.to_query s in
  let mine = Saved_search.where Saved_search.([%q user = uid]) in
  match List.find_opt (fun (x : Saved_search.t) -> x.query = query) mine with
  | Some x -> x (* saving the same search twice keeps one *)
  | None ->
    if List.length mine >= max_per_seeker then raise Too_many_searches;
    Saved_search.create
      { id = ""; user = uid; email = Access.email_of uid; query; label = Finder.describe s;
        created_at = Fennec.Pulse.Schedule.now (); last_sent = 0. }

let[@workflow] forget (uid : string) (id : string) : unit =
  match Saved_search.find_one Saved_search.([%q id = id && user = uid]) with
  | Some x -> Saved_search.delete x
  | None -> ()

let quiet_hours = 20. *. 3600.

let digest_at ~now =
  let by_user = Hashtbl.create 16 in
  List.iter (fun (x : Saved_search.t) -> Hashtbl.replace by_user x.user (x :: Option.value (Hashtbl.find_opt by_user x.user) ~default:[]))
    (Saved_search.all ~sort:Saved_search.([%sort created_at asc]) ());
  Hashtbl.iter
    (fun _uid (searches : Saved_search.t list) ->
      let searches = List.rev searches in
      if not (List.exists (fun (x : Saved_search.t) -> now -. x.last_sent < quiet_hours) searches) then begin
        let groups =
          List.filter_map
            (fun (x : Saved_search.t) ->
              let since = Float.max x.created_at x.last_sent in
              match Finder.run ~since (Finder.of_query x.query) with [] -> None | ls -> Some (x.label, ls))
            searches
        in
        match (groups, searches) with
        | [], _ | _, [] -> ()
        | _, first :: _ ->
          List.iter (fun (x : Saved_search.t) -> ignore (Saved_search.save { x with last_sent = now })) searches;
          New_dens.send_to (Fennec.Mail.Address.v first.email) groups
      end)
    by_user

let[@cron "0 7 * * *"] daily_digest () = digest_at ~now:(Fennec.Pulse.Schedule.now ())
