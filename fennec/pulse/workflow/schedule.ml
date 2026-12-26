(* Schedule — recurring jobs ([@cron] / [@every]) that run AT-MOST-ONCE across horizontally-scaled
   replicas. On each due tick a replica tries to CLAIM (job, slot) with a unique insert into the
   internal [_fennec_cron] collection; the unique (job, slot) index means only one replica's insert
   wins, so the job body runs once per slot cluster-wide. It is lock-free (no lease to renew, so no
   deadlock and no orphaned lock if a replica dies mid-run), self-pruning (old claims are removed by
   timestamp), and degrades to "always succeeds" on a single server. Times are UTC so replicas in
   different zones agree on slot boundaries.

   The cron matcher and the [tick] pass are pure/deterministic (time is an argument) so they unit-test
   without the fiber; [start] forks the resident loop into the server's switch at boot. The reactions
   ppx emits {!every} / {!cron} from [@every] / [@cron] annotations. *)

module D = Fennec_data
module B = Bson

type schedule =
  | Every of float (* seconds between runs *)
  | Cron of (Unix.tm -> bool) (* matches a broken-down UTC time *)

type job = {
  jname : string;
  sched : schedule;
  body : unit -> unit;
  mutable last_slot : int option; (* local memo: the last slot this replica acted on *)
  mutable running : bool;
}

let jobs : job list ref = ref []

(* the names of all registered jobs (the function names the [@cron]/[@every] ppx used) — for diagnostics
   and for proving the wiring manifest force-linked a workflow that nothing else references *)
let job_names () = List.map (fun (j : job) -> j.jname) !jobs

(* ---- cron parsing (5 fields: minute hour day-of-month month day-of-week, UTC) ----------------- *)

(* What can never fire is refused, for nobody would find out that it does not. *)
let cron_matcher (expr : string) : Unix.tm -> bool =
  let wrong fmt = Printf.ksprintf (fun why -> invalid_arg (Printf.sprintf "cron: %s, in %S" why expr)) fmt in
  (* one field → a membership predicate over its value range. Supports [*], [a], [a-b], a step behind each of them ([a/n] goes on
     to the end) and comma lists of those. *)
  let field what ~lo ~hi ?(note = "") spec =
    let number text =
      match int_of_string_opt text with Some n when n >= lo && n <= hi -> n | _ -> wrong "%s is no %s (%d to %d%s)" text what lo hi note
    in
    let one part =
      let base, step =
        match String.index_opt part '/' with
        | None -> (part, None)
        | Some i -> (
          match int_of_string_opt (String.sub part (i + 1) (String.length part - i - 1)) with
          | Some n when n > 0 -> (String.sub part 0 i, Some n)
          | _ -> wrong "a step is at least 1")
      in
      let first, last =
        match String.split_on_char '-' base with
        | [ "*" ] -> (lo, hi)
        | [ from; upto ] -> (number from, number upto)
        | _ -> (number base, if step = None then number base else hi)
      in
      if first > last then wrong "%s goes backwards" base;
      fun v -> v >= first && v <= last && (v - first) mod Option.value step ~default:1 = 0
    in
    let preds = List.map one (String.split_on_char ',' spec) in
    fun v -> List.exists (fun p -> p v) preds
  in
  match List.filter (fun s -> s <> "") (String.split_on_char ' ' expr) with
  | [ mi; ho; dom; mo; dow ] ->
      let fmin = field "minute" ~lo:0 ~hi:59 mi in
      let fhour = field "hour" ~lo:0 ~hi:23 ho in
      let fdom = field "day of the month" ~lo:1 ~hi:31 dom in
      let fmonth = field "month" ~lo:1 ~hi:12 mo in
      let fdow = field "day of the week" ~lo:0 ~hi:7 ~note:", Sunday is both" dow in
      let fdow day = fdow day || (day = 0 && fdow 7) in
      let dom_restricted = dom <> "*" and dow_restricted = dow <> "*" in
      let days = [| 31; 29; 31; 30; 31; 30; 31; 31; 30; 31; 30; 31 |] in
      let exists month = fmonth month && List.exists fdom (List.init days.(month - 1) succ) in
      if (not dow_restricted) && not (List.exists exists (List.init 12 succ)) then wrong "there is no such day";
      fun tm ->
        (* standard crontab quirk: when BOTH day-of-month and day-of-week are restricted, the day
           matches if EITHER does; otherwise both must match. *)
        let day_ok =
          if dom_restricted && dow_restricted then fdom tm.Unix.tm_mday || fdow tm.Unix.tm_wday
          else fdom tm.Unix.tm_mday && fdow tm.Unix.tm_wday
        in
        fmin tm.Unix.tm_min && fhour tm.Unix.tm_hour && fmonth (tm.Unix.tm_mon + 1) && day_ok
  | _ -> invalid_arg (Printf.sprintf "cron: expected five fields (minute hour day month weekday), got %S" expr)

(* exposed for testing: does [expr] fire at unix time [t] (interpreted UTC)? *)
let cron_matches expr t = (cron_matcher expr) (Unix.gmtime t)

(* 600 s is 00:10 on the first of January 1970, a Thursday *)
let%test "a field of a cron line is a number, a list, a range or steps" =
  cron_matches "*/5 * * * *" 600. && (not (cron_matches "*/5 * * * *" 420.))
  && cron_matches "30 * * * *" 1800. && cron_matches "0,30 * * * *" 1800.
  && cron_matches "0-5 * * * *" 180. && (not (cron_matches "0-5 * * * *" 420.))
  && cron_matches "0 0 * * *" 0. && not (cron_matches "0 0 * * *" 600.)

let%test "Sunday is 0 and 7, and Monday is neither" =
  let sunday = 3. *. 86400. in
  List.for_all (fun day -> cron_matches ("0 0 * * " ^ day) sunday) [ "0"; "7"; "5-7" ] && not (cron_matches "0 0 * * 7" (sunday +. 86400.))

let%test "steps behind a number go on from there: from the 5th minute on, every fifteen" =
  List.map (fun minute -> cron_matches "5/15 * * * *" (minute *. 60.)) [ 0.; 5.; 20.; 50.; 55. ] = [ false; true; true; true; false ]

let%test_unit "a cron line that can never fire is refused, and says why" =
  List.iter
    (fun (expr, why) -> Hunt_unit.check_eq ~show:Fun.id expr ~expected:why ~got:(match cron_matches expr 0. with _ -> "taken" | exception Invalid_argument why -> why))
    [ ("0 24 * * *", {|cron: 24 is no hour (0 to 23), in "0 24 * * *"|});
      ("60 * * * *", {|cron: 60 is no minute (0 to 59), in "60 * * * *"|});
      ("0 0 0 * *", {|cron: 0 is no day of the month (1 to 31), in "0 0 0 * *"|});
      ("0 0 * JAN *", {|cron: JAN is no month (1 to 12), in "0 0 * JAN *"|});
      ("0 7 * * MON", {|cron: MON is no day of the week (0 to 7, Sunday is both), in "0 7 * * MON"|});
      ("0 22-6 * * *", {|cron: 22-6 goes backwards, in "0 22-6 * * *"|});
      ("*/0 * * * *", {|cron: a step is at least 1, in "*/0 * * * *"|});
      ("0 0 30 2 *", {|cron: there is no such day, in "0 0 30 2 *"|});
      ("@daily", {|cron: expected five fields (minute hour day month weekday), got "@daily"|}) ]

(* ---- registration (the ppx emits these from [@every] / [@cron]) ------------------------------- *)

let every seconds ~name body =
  if not (seconds > 0.) then invalid_arg (Printf.sprintf "every: %g seconds, for the job %s" seconds name);
  jobs := !jobs @ [ { jname = name; sched = Every seconds; body; last_slot = None; running = false } ]

let%test "every so many seconds, but not every none" = match every 0. ~name:"never" ignore with () -> false | exception Invalid_argument _ -> true

let cron expr ~name body =
  let m = cron_matcher expr in
  jobs := !jobs @ [ { jname = name; sched = Cron m; body; last_slot = None; running = false } ]

let minute_of now = int_of_float (now /. 60.)

(* the slot that is due at UTC time [now]: [Every] buckets by duration; [Cron] has the unix-minute, the latest one
   that matches of those after [since], if there is one. *)
let slot_of job ~since now =
  match job.sched with
  | Every dur -> Some (int_of_float (now /. dur))
  | Cron matches ->
    let rec latest minute =
      if minute <= since then None else if matches (Unix.gmtime (float minute *. 60.)) then Some minute else latest (minute - 1)
    in
    latest (minute_of now)

(* ---- the at-most-once claim -------------------------------------------------------------------- *)

let claim_coll_name = "_fennec_cron"

type claim = Claimed | Taken | Failed

(* try to claim (job, slot) by a unique insert; the unique (job, slot) index rejects a second
   replica's attempt. A FRESH _id per attempt is required — minimongo overwrites a same-_id insert
   rather than colliding, so the (job, slot) index is what enforces the claim, uniformly across
   backends. *)
let claim_in coll ~job ~slot ~at : claim =
  match D.insert coll (B.doc [ ("job", B.str job); ("slot", B.int slot); ("at", B.int at) ]) with
  | _ -> Claimed
  | exception Burrow_core.Refused.Refused (n, _) when n = Burrow_core.Refused.duplicate_key -> Taken
  | exception _ -> Failed (* what else went wrong is tried again *)

let claim_index_ready = ref false
let cron_coll () = D.collection ~name:claim_coll_name ()

(* without it each replica would run each job, so nothing runs before it is there *)
let ensure_claim_index coll =
  if not !claim_index_ready then begin
    D.ensure_index coll ~name:"uniq_job_slot" ~keys:(B.doc [ ("job", B.int 1); ("slot", B.int 1) ]) ~unique:true ~sparse:false;
    claim_index_ready := true
  end

let%fixture claims () = let coll = D.in_memory () in claim_index_ready := false; ensure_claim_index coll; coll

let%test "of those who claim a job for a moment one has it" =
  let coll = claims () in
  let claim job slot = claim_in coll ~job ~slot ~at:0 in
  let first = claim "j" 1 in
  let again = claim "j" 1 in
  first = Claimed && again = Taken && claim "j" 2 = Claimed && claim "k" 1 = Claimed

(* clear the registry (tests; a future hot-reload), after which there may be another database, too *)
let reset () = jobs := []; claim_index_ready := false

(* Claims are pruned so that [_fennec_cron] stays bounded, but not before their slot is over: a server that starts anew would run
   a daily job once more. *)
let retain_seconds = 3600.

let prune coll ~now =
  let longest = List.fold_left (fun longest job -> match job.sched with Every seconds -> max longest seconds | Cron _ -> longest) 0. !jobs in
  let known = B.int (int_of_float (now -. retain_seconds -. longest)) in
  try ignore (D.remove coll (B.doc [ ("at", B.doc [ ("$lt", known) ]) ])) with _ -> ()

(* the pinned "now" — the time of the tick a job is running for, or the moment {!as_of} replays. A job
   that compares against it (expire what is older than 30 days, mail what is new since the last run) is
   exact for its slot and deterministic under a test-driven [tick ~now]. FIBER-local (inherited by the
   fibers it forks): a job that yields on IO never lends its frozen time to a request served meanwhile on
   the same domain. Outside a scheduler (a plain unit test), a plain ref. *)
let pinned_key : float Eio.Fiber.key = Eio.Fiber.create_key ()
let pinned_fallback : float option ref = ref None

let pinned () = match (try Eio.Fiber.get pinned_key with Stdlib.Effect.Unhandled _ -> None) with Some _ as t -> t | None -> !pinned_fallback

let now () = match pinned () with Some t -> t | None -> Unix.gettimeofday ()

let as_of t body =
  match (try `Eio (ignore (Eio.Fiber.get pinned_key : float option)) with Stdlib.Effect.Unhandled _ -> `Plain) with
  | `Eio () -> Eio.Fiber.with_binding pinned_key t body
  | `Plain ->
    let prev = !pinned_fallback in
    pinned_fallback := Some t;
    Fun.protect ~finally:(fun () -> pinned_fallback := prev) body

let%fixture is_wall_clock moment = abs_float (moment -. Unix.gettimeofday ()) < 5.

let%test "as_of: a moment is now for as long as the block lasts, also in another one" =
  as_of 3. now = 3. && as_of 3. (fun () -> let inner = as_of 4. now in (inner, now ())) = (4., 3.) && is_wall_clock (now ())

let%test "as_of: the moment is that of the fiber and of those it starts, and nobody else's" =
  let own = ref 0. and other = ref 0. and forked = ref 0. in
  Eio_main.run (fun _env ->
      Eio.Fiber.both
        (fun () -> as_of 5. (fun () -> Eio.Fiber.yield (); Eio.Fiber.yield (); own := now (); Eio.Fiber.both (fun () -> forked := now ()) ignore))
        (fun () -> Eio.Fiber.yield (); other := now ()));
  !own = 5. && !forked = 5. && is_wall_clock !other

(* A job that is broken off has done nothing, for its transaction is gone. So its turn is free again, for the next server or another one.
   One of a server that dies without a word is not: nobody can say how far it was. *)
let give_back coll ~job ~slot =
  Eio.Cancel.protect @@ fun () ->
  try ignore (D.update coll (B.doc [ ("job", B.str job); ("slot", B.int slot) ]) (B.doc [ ("$set", B.doc [ ("free", B.bool true) ]) ])) with _ -> ()

(* A single due-check pass at [now] over [coll]: each job that is due is claimed, and [run] gets what does it, in its own
   transaction, isolated. A job never runs beside itself on one server. Whether all jobs have been seen to: one that could not be
   claimed, or still runs from the last time, has to be looked at again. *)
let run_claimed coll job ~slot ~now ~run =
  job.last_slot <- Some slot;
  job.running <- true;
  run (fun () ->
      Fun.protect ~finally:(fun () -> job.running <- false) @@ fun () ->
      try Underway.during (fun () -> as_of now (fun () -> Burrow_db.transaction job.body)) with
      | Eio.Cancel.Cancelled _ as e -> give_back coll ~job:job.jname ~slot; raise e
      | e -> Printf.eprintf "fennec: scheduled job %s raised: %s\n%!" job.jname (Printexc.to_string e))

(* The turns that somebody has given back, as of when they were due. One of a job that has had a later turn since is not worth it any more. *)
let take_over coll ~run =
  let free = B.doc [ ("free", B.bool true) ] in
  List.iter
    (fun claim ->
      match (B.get claim "_id", B.get_int claim "slot", B.get_int claim "at", Option.bind (B.get_string claim "job") (fun name -> List.find_opt (fun job -> job.jname = name) !jobs)) with
      | Some id, Some slot, Some at, Some job when not job.running ->
        let ours = D.update coll (B.doc [ ("_id", id); ("free", B.bool true) ]) (B.doc [ ("$unset", B.doc [ ("free", B.int 1) ]) ]) = 1 in
        if ours && Option.value job.last_slot ~default:slot <= slot then run_claimed coll job ~slot ~now:(float_of_int at) ~run
      | _ -> ())
    (D.find coll (Burrow_core.Backend.query ~selector:free ()))

let pass coll ~since ~now ~run =
  ensure_claim_index coll;
  let see_to job =
    match slot_of job ~since now with
    | None -> true
    | slot when slot = job.last_slot -> true
    | Some _ when job.running -> false
    | Some slot -> (
      match claim_in coll ~job:job.jname ~slot ~at:(int_of_float now) with
      | Failed -> false
      | Taken -> job.last_slot <- Some slot; true (* another replica owns this slot *)
      | Claimed -> run_claimed coll job ~slot ~now ~run; true)
  in
  List.fold_left (fun all job -> see_to job && all) true !jobs

(* what is due in the minute of [now], one job after the other *)
let tick coll ~now = ignore (pass coll ~since:(minute_of now - 1) ~now ~run:(fun job -> job ()))

let%fixture day n = float_of_int (n * 86400)

let%test "a job that runs every ten seconds runs once in ten seconds" =
  reset ();
  let ran = ref 0 and coll = D.in_memory () in
  every 10. ~name:"j" (fun () -> incr ran);
  let after moments = List.iter (fun now -> tick coll ~now) moments; !ran in
  after [ 5.; 6. ] = 1 && after [ 15. ] = 2

let%test "a job of a cron line runs once in each minute that it names, and in no other" =
  reset ();
  let ran = ref 0 and coll = D.in_memory () in
  cron "*/5 * * * *" ~name:"c" (fun () -> incr ran);
  let after moments = List.iter (fun now -> tick coll ~now) moments; !ran in
  after [ 600.; 620. ] = 1 && after [ 660. ] = 1 && after [ 900. ] = 2

let%test "for a job it is the moment of its tick" =
  reset ();
  let seen = ref [] in
  cron "0 3 * * *" ~name:"daily" (fun () -> seen := now () :: !seen);
  tick (D.in_memory ()) ~now:(day 30 +. 10800.);
  !seen = [ day 30 +. 10800. ] && is_wall_clock (now ())

(* one pass over the app's own claim collection — what the resident loop runs each second, callable
   from a test with a frozen [now] *)
let run_due ~now = tick (cron_coll ()) ~now

let%test "run_due: what is due at a moment runs once, on the claims of the app" =
  reset ();
  let seen = ref [] in
  cron "0 7 * * *" ~name:"digest" (fun () -> seen := now () :: !seen);
  Hand_clock.serving (fun _sw -> List.iter (fun second -> run_due ~now:(day 2 +. second)) [ 25200.; 25230.; 28800. ]);
  !seen = [ day 2 +. 25200. ]

(* ---- the resident scheduler fiber ------------------------------------------------------------- *)

let tick_interval = 1.0

(* a turn is given back when servers come and go, which is seldom: so often they are looked for, in ticks *)
let look_for_free = 10

(* So late may a cron job still run, in minutes: its minute can pass while the database lets nobody write, or while it runs from
   the last time. That is less than claims are kept, or two replicas could run it. *)
let latest_start = 30

(* fork the scheduler into the server's switch at boot. A no-op when there are no scheduled jobs, so
   apps without [@cron]/[@every] pay nothing. Each job has a fiber of its own: one that takes long holds up no other. *)
let start ~sw ~clock =
  let daemon f = Eio.Fiber.fork_daemon ~sw (fun () -> f (); `Stop_daemon) in
  let told = ref "" in
  let rec loop ~since ~pruned ~round =
    if Underway.is_ending () then () else
    let now = Eio.Time.now clock in
    let since = max since (minute_of now - latest_start) in
    let since =
      match
        let all = pass (cron_coll ()) ~since ~now ~run:daemon in
        if round mod look_for_free = 0 then take_over (cron_coll ()) ~run:daemon;
        all
      with
      | all -> told := ""; if all then minute_of now else since
      | exception (Eio.Cancel.Cancelled _ as e) -> raise e
      | exception e ->
        let why = Printexc.to_string e in
        if why <> !told then Printf.eprintf "fennec: the scheduled jobs cannot run: %s\n%!" why;
        told := why;
        since
    in
    let pruned = if now -. pruned > retain_seconds then (prune (cron_coll ()) ~now; now) else pruned in
    Eio.Time.sleep clock tick_interval;
    loop ~since ~pruned ~round:(round + 1)
  in
  let now = Eio.Time.now clock in
  if !jobs <> [] then daemon (fun () -> loop ~since:(minute_of now - 1) ~pruned:now ~round:0)

(* a server that starts at [moment], and goes on for as long as [f] does *)
let%fixture started moment f =
  Eio.Switch.run @@ fun sw ->
  let hand = Hand_clock.make moment in
  start ~sw ~clock:(Hand_clock.clock hand);
  f (fun ?(step = 1.) seconds -> for _ = 1 to int_of_float (seconds /. step) do Hand_clock.after hand step done)

let%test "the jobs begin at once, and do not keep a server that ends" =
  reset ();
  let ran = ref false in
  every 1. ~name:"shutdown" (fun () -> ran := true);
  Hand_clock.serving (fun _sw -> started 0. (fun _after -> Hand_clock.settle ()));
  !ran

let%test_unit "a job that takes long holds up no other, and none is missed" =
  reset ();
  let ran = ref [] and gate, open_ = Eio.Promise.create () in
  let note name () = ran := (name, now ()) :: !ran in
  cron "59 2 * * *" ~name:"long" (fun () -> note "long" (); Eio.Promise.await gate);
  cron "0 3 * * *" ~name:"nightly" (note "nightly");
  every 10. ~name:"sweep" (note "sweep");
  let at name = List.filter_map (fun (one, moment) -> if one = name then Some moment else None) !ran in
  let two_fifty_nine = day 9 +. (2. *. 3600.) +. (59. *. 60.) in
  Hand_clock.serving (fun _sw ->
      started two_fifty_nine (fun after ->
          after ~step:3. 180.;
          Eio.Promise.resolve open_ ();
          after 20.;
          Hunt_unit.check "a job whose minute passes meanwhile runs all the same, once"
            (match at "nightly" with [ moment ] -> moment >= two_fifty_nine +. 60. | _ -> false);
          Hunt_unit.check "the long one runs once, too" (List.length (at "long") = 1);
          Hunt_unit.check "and then all goes on" (List.exists (fun moment -> moment > two_fifty_nine +. 180.) (at "sweep"))))

let%test_unit "a job never runs beside itself, and does once afterwards what it has missed" =
  reset ();
  let runs = ref 0 and gate, open_ = Eio.Promise.create () in
  cron "0-5 3 * * *" ~name:"slow" (fun () -> incr runs; Eio.Promise.await gate);
  Hand_clock.serving (fun _sw ->
      started (day 10 +. (3. *. 3600.)) (fun after ->
          after ~step:5. 420.;
          Hunt_unit.check "while it runs" (!runs = 1);
          Eio.Promise.resolve open_ ();
          after ~step:5. 60.;
          Hunt_unit.check "afterwards" (!runs = 2)))

let%test_unit "a daily job runs once a day, also if the server starts anew" =
  let ran = ref 0 in
  Hand_clock.serving (fun _sw ->
      let server_from hour ~hours =
        reset ();
        every 86400. ~name:"daily" (fun () -> incr ran);
        started (day 12 +. (hour *. 3600.)) (fun after -> after ~step:600. (hours *. 3600.))
      in
      server_from 1. ~hours:5.;
      server_from 7. ~hours:5.;
      Hunt_unit.check "that day" (!ran = 1);
      server_from 25. ~hours:1.;
      Hunt_unit.check "and once more on the next one" (!ran = 2))

let%test_unit "a job that the end of its server breaks off runs on the next one, as of its moment" =
  let done_at = ref [] and begun = ref 0 in
  let nightly = day 20 +. 10800. in
  Hand_clock.serving (fun _sw ->
      let server_from moment ~seconds body =
        reset ();
        cron "0 3 * * *" ~name:"nightly" body;
        started moment (fun after -> after seconds)
      in
      server_from nightly ~seconds:5. (fun () -> incr begun; Eio.Fiber.await_cancel ());
      server_from (nightly +. 600.) ~seconds:5. (fun () -> done_at := now () :: !done_at);
      server_from (nightly +. 700.) ~seconds:20. (fun () -> done_at := now () :: !done_at));
  Hunt_unit.check "it had begun" (!begun = 1);
  Hunt_unit.check "once more, and then not again" (!done_at = [ nightly ])

let%test_unit "a server that ends begins no job, and waits for the one that runs" =
  Underway.reset ();
  let ran = ref [] in
  reset ();
  every 10. ~name:"long" (fun () -> ran := "begun" :: !ran; Eio.Fiber.yield (); ran := "done" :: !ran);
  Hand_clock.serving (fun _sw -> started 0. (fun after -> after 1.; Underway.begin_to_end (); after 60.));
  Underway.reset ();
  Hunt_unit.check "one turn, whole" (!ran = [ "done"; "begun" ])
