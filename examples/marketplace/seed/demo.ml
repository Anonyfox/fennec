(* The demo board (development only — see the dune file). Local throwaway accounts, all with the password
   "open-sesame":

     warden  — moderator (signs in on the admin endpoint: the moderation queue)
     oasis   — employer, owns Oasis Works
     rumi    — seeker

   A second org (Dune & Daughters) has no sign-in; it just makes the board look lived-in. Seeded once,
   when the listings collection is empty. *)

module Accounts = Fennec.Accounts

let password = "open-sesame"

let account ~username ~email role =
  let acc = Accounts.current () in
  match Accounts.create_user acc ~username ~email ~password () with
  | Ok u -> ignore (Accounts.grant_role acc u.id role); u.id
  | Error _ -> (
    (* already there (a restart with a durable dev database) *)
    match Accounts.find_user acc (Accounts.By_username username) with Ok (Some u) -> u.id | _ -> "")

let org ~owner ~slug ~name ~about ~contact =
  match Org.find_one Org.([%q slug = slug]) with
  | Some o -> o
  | None -> Org.create { id = ""; slug; name; about; website = ""; contact; owner; created_at = Unix.gettimeofday () }

type den = string * string * Listing.region * Listing.den_type * bool * int * int * float

let dens : den list =
  [ ("Night watch at the east well", "Keep the east well safe from dusk to dawn; lantern provided.", Oasis, Full_time, false, 38_000, 46_000, 1.);
    ("Burrow architect", "Design cool, deep, three-chamber burrows for growing families.", Erg, Full_time, true, 62_000, 80_000, 3.);
    ("Seasonal date picker", "The date harvest needs quick paws for eight weeks.", Oasis, Seasonal, false, 18_000, 22_000, 4.);
    ("Caravan scout", "Ride ahead of the caravan and read the dunes. Remote by nature.", Erg, Contract, true, 50_000, 64_000, 6.);
    ("Den keeper (part-time)", "Sweep, air and tidy four family dens, mornings only.", Wadi, Part_time, false, 16_000, 19_000, 9.);
    ("Star chart cartographer", "Map the night sky for desert navigators; work from your own den.", Plateau, Contract, true, 70_000, 90_000, 12.);
    ("Water-finder apprentice", "Learn to find the water under the sand from the best.", Wadi, Full_time, false, 24_000, 30_000, 15.);
    ("Coastal fog harvester", "Run the fog nets that water the coast settlements.", Coast, Full_time, false, 41_000, 49_000, 20.);
    ("Shade-sail rigger", "Rig and repair the market's shade sails before the summer.", Oasis, Contract, false, 30_000, 36_000, 25.) ]

let seed () =
  if Listing.count [] = 0 then begin
    ignore (account ~username:"warden" ~email:"warden@denhunt.example" Access.moderator);
    ignore (account ~username:"rumi" ~email:"rumi@dunes.example" Access.seeker);
    let oasis_owner = account ~username:"oasis" ~email:"hiring@oasis-works.example" Access.employer in
    let oasis =
      org ~owner:oasis_owner ~slug:"oasis-works" ~name:"Oasis Works" ~contact:"hiring@oasis-works.example"
        ~about:"We keep the oasis towns running: wells, markets, and the shade over them."
    in
    let dune =
      org ~owner:"seed:dune-and-daughters" ~slug:"dune-and-daughters" ~name:"Dune & Daughters"
        ~contact:"jobs@dune-daughters.example" ~about:"Three generations of caravans, scouts and star-readers."
    in
    let now = Unix.gettimeofday () in
    List.iteri
      (fun i ((title, summary, region, den_type, remote, salary_min, salary_max, age) : den) ->
        let (o : Org.t) = if i mod 2 = 0 then oasis else dune in
        let at = now -. (age *. Fur.Time.days 1) in
        let ev status who = { Listing.Event.status; by = o.owner; who; at; note = "" } in
        ignore
          (Listing.create
             { id = ""; slug = Posting.slugify title; org = o.id; org_name = o.name; title; summary;
               description = summary ^ "\n\nAsk us anything — we answer every application within a week.";
               region; den_type; remote; salary_min; salary_max; status = Published; reason = ""; posted_by = o.owner;
               created_at = at; published_at = at; renew_mailed = false;
               history = [ ev Draft o.name; ev Pending o.name; { (ev Published "warden") with by = "seed" } ] }))
      dens;
    (* one den waiting in the queue, so the moderator has something to do *)
    ignore
      (Listing.create
         { id = ""; slug = Posting.slugify "Sandstorm forecaster"; org = oasis.id; org_name = oasis.name;
           title = "Sandstorm forecaster"; summary = "Read the wind and warn the towns a day ahead.";
           description = "Read the wind and warn the towns a day ahead. Instruments provided.";
           region = Plateau; den_type = Full_time; remote = true; salary_min = 55_000; salary_max = 65_000;
           status = Pending; reason = ""; posted_by = oasis_owner; created_at = now; published_at = 0.;
           renew_mailed = false;
           history =
             [ { status = Draft; by = oasis_owner; who = "oasis"; at = now; note = "" };
               { status = Pending; by = oasis_owner; who = "oasis"; at = now; note = "" } ] })
  end
