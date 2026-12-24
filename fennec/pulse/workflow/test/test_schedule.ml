(* Schedule: the cron matcher (UTC), the at-most-once unique-insert claim, and the deterministic
   tick (every-jobs run once per duration slot; cron-jobs once per matching minute). *)

module S = Fennec_pulse_workflow.Schedule
module D = Fennec_mongo_dynamic.Dynamic
module B = Bson

let check msg c = if c then Printf.printf "  ok: %s\n%!" msg else (Printf.printf "  FAIL: %s\n%!" msg; exit 1)

(* a clock that is set by hand, and wakes those who wait for a moment that has come *)
module By_hand = struct
  type t = { mutable now : float; moved : Eio.Condition.t }
  type time = float

  let now t = t.now
  let rec sleep_until t moment = if t.now < moment then (Eio.Condition.await_no_mutex t.moved; sleep_until t moment)
  let make now = { now; moved = Eio.Condition.create () }
  let clock t : float Eio.Time.clock_ty Eio.Resource.t = Eio.Resource.T (t, Eio.Time.Pi.clock (module struct type nonrec t = t type nonrec time = time let now = now let sleep_until = sleep_until end))
  let after t seconds = t.now <- t.now +. seconds; Eio.Condition.broadcast t.moved; for _ = 1 to 20 do Eio.Fiber.yield () done
end

let uniq coll =
  D.ensure_index coll ~name:"uniq_job_slot"
    ~keys:(B.doc [ ("job", B.int 1); ("slot", B.int 1) ])
    ~unique:true ~sparse:false

let () =
  (* cron matcher (unix seconds interpreted UTC; 600s = 1970-01-01 00:10:00) *)
  check "*/5 matches 00:10" (S.cron_matches "*/5 * * * *" 600.);
  check "*/5 rejects 00:07" (not (S.cron_matches "*/5 * * * *" 420.));
  check "explicit minute 30" (S.cron_matches "30 * * * *" 1800.);
  check "list 0,30 matches 00:30" (S.cron_matches "0,30 * * * *" 1800.);
  check "range 0-5 matches 00:03" (S.cron_matches "0-5 * * * *" 180.);
  check "range 0-5 rejects 00:07" (not (S.cron_matches "0-5 * * * *" 420.));
  check "hour field: 0 0 matches midnight" (S.cron_matches "0 0 * * *" 0.);
  check "hour field: 0 0 rejects 00:10" (not (S.cron_matches "0 0 * * *" 600.));

  let sunday = 3. *. 86400. (* the first one of 1970 *) in
  check "Sunday is 0 and 7" (S.cron_matches "0 0 * * 0" sunday && S.cron_matches "0 0 * * 7" sunday && S.cron_matches "0 0 * * 5-7" sunday);
  check "and Monday is neither" (not (S.cron_matches "0 0 * * 7" (sunday +. 86400.)));
  check "from the 5th minute on, every fifteen" (List.map (fun minute -> S.cron_matches "5/15 * * * *" (minute *. 60.)) [ 0.; 5.; 20.; 50.; 55. ] = [ false; true; true; true; false ]);
  let refused expr = match S.cron_matches expr 0. with _ -> None | exception Invalid_argument why -> Some why | exception e -> Some ("raised " ^ Printexc.to_string e) in
  List.iter
    (fun (expr, why) ->
      let got = refused expr in
      check (Printf.sprintf "%S is refused (%s)" expr (Option.value got ~default:"no")) (got = Some why))
    [ ("0 24 * * *", {|cron: 24 is no hour (0 to 23), in "0 24 * * *"|});
      ("60 * * * *", {|cron: 60 is no minute (0 to 59), in "60 * * * *"|});
      ("0 0 0 * *", {|cron: 0 is no day of the month (1 to 31), in "0 0 0 * *"|});
      ("0 0 * JAN *", {|cron: JAN is no month (1 to 12), in "0 0 * JAN *"|});
      ("0 7 * * MON", {|cron: MON is no day of the week (0 to 7, Sunday is both), in "0 7 * * MON"|});
      ("0 22-6 * * *", {|cron: 22-6 goes backwards, in "0 22-6 * * *"|});
      ("*/0 * * * *", {|cron: a step is at least 1, in "*/0 * * * *"|});
      ("0 0 30 2 *", {|cron: there is no such day, in "0 0 30 2 *"|});
      ("@daily", {|cron: expected five fields (minute hour day month weekday), got "@daily"|}) ];
  check "every so many seconds, but not every none" (match S.every 0. ~name:"never" ignore with () -> false | exception Invalid_argument _ -> true);

  (* the at-most-once claim: first wins, a second attempt at the same (job, slot) is Taken *)
  let coll = D.mem (Minimongo.create ()) in
  uniq coll;
  check "first claim wins" (S.claim_in coll ~job:"j" ~slot:1 ~at:0 = S.Claimed);
  check "second claim of the same slot is taken" (S.claim_in coll ~job:"j" ~slot:1 ~at:0 = S.Taken);
  check "claim of the next slot wins" (S.claim_in coll ~job:"j" ~slot:2 ~at:0 = S.Claimed);
  check "claim of another job at the same slot wins" (S.claim_in coll ~job:"k" ~slot:1 ~at:0 = S.Claimed);

  (* every-job: runs once per duration slot (the local memo prevents re-run within a slot) *)
  S.reset ();
  let ran = ref 0 in
  S.every 10. ~name:"j" (fun () -> incr ran);
  let coll = D.mem (Minimongo.create ()) in
  uniq coll;
  S.tick coll ~now:5.;
  S.tick coll ~now:6.;
  check "every ran once in slot 0" (!ran = 1);
  S.tick coll ~now:15.;
  check "every ran again in slot 1" (!ran = 2);

  (* cron-job: runs once per matching minute, never on a non-matching minute *)
  S.reset ();
  let ran = ref 0 in
  S.cron "*/5 * * * *" ~name:"c" (fun () -> incr ran);
  let coll = D.mem (Minimongo.create ()) in
  uniq coll;
  S.tick coll ~now:600.;
  S.tick coll ~now:620.;
  check "cron ran once at the matching minute" (!ran = 1);
  S.tick coll ~now:660.;
  check "cron did not run at a non-matching minute" (!ran = 1);
  S.tick coll ~now:900.;
  check "cron ran at the next matching minute" (!ran = 2);

  (* a job sees its TICK's time as now — frozen in a test, exact for its slot in production *)
  S.reset ();
  let seen = ref [] in
  S.cron "0 3 * * *" ~name:"daily" (fun () -> seen := S.now () :: !seen);
  let coll = D.mem (Minimongo.create ()) in
  uniq coll;
  let day n = float_of_int (n * 86400) in
  S.tick coll ~now:(day 30 +. 10800.);
  check "the job's now is its tick's time, not the wall clock" (!seen = [ day 30 +. 10800. ]);
  check "outside a job, now is the wall clock" (abs_float (S.now () -. Unix.gettimeofday ()) < 5.);

  Unix.putenv "MONGO_URL" ":memory:";
  S.reset ();
  let ran = ref false in
  S.every 1. ~name:"shutdown" (fun () -> ran := true);
  Eio_main.run (fun env ->
      let clock = Eio.Stdenv.clock env in
      Eio.Time.with_timeout_exn clock 2. (fun () ->
          Eio.Switch.run (fun sw ->
              D.set_switch sw;
              S.start ~sw ~clock)));
  check "scheduled job runs and releases the switch" !ran;

  (* one job that takes its time, while others are due *)
  S.reset ();
  let ran = ref [] and gate, open_ = Eio.Promise.create () in
  let note name () = ran := (name, S.now ()) :: !ran in
  S.cron "59 2 * * *" ~name:"long" (fun () -> note "long" (); Eio.Promise.await gate);
  S.cron "0 3 * * *" ~name:"nightly" (note "nightly");
  S.every 10. ~name:"sweep" (note "sweep");
  let at name = List.filter_map (fun (one, moment) -> if one = name then Some moment else None) !ran in
  Eio_main.run (fun _env ->
      Eio.Switch.run (fun sw ->
          D.set_switch sw;
          let two_fifty_nine = day 9 +. (2. *. 3600.) +. (59. *. 60.) in
          let hand = By_hand.make two_fifty_nine in
          S.start ~sw ~clock:(By_hand.clock hand);
          for _ = 1 to 180 do By_hand.after hand 1. done;
          Eio.Promise.resolve open_ ();
          for _ = 1 to 20 do By_hand.after hand 1. done;
          check "a job whose minute passes while another one takes long runs all the same, once"
            (match at "nightly" with [ moment ] -> moment >= two_fifty_nine +. 60. | _ -> false);
          check "the long one runs once, too" (List.length (at "long") = 1);
          check "and then all goes on" (List.exists (fun moment -> moment > two_fifty_nine +. 180.) (at "sweep"))));

  (* a job that is due again while it still runs *)
  S.reset ();
  let runs = ref 0 and gate, open_ = Eio.Promise.create () in
  S.cron "0-5 3 * * *" ~name:"slow" (fun () -> incr runs; Eio.Promise.await gate);
  Eio_main.run (fun _env ->
      Eio.Switch.run (fun sw ->
          D.set_switch sw;
          let hand = By_hand.make (day 10 +. (3. *. 3600.)) in
          S.start ~sw ~clock:(By_hand.clock hand);
          for _ = 1 to 420 do By_hand.after hand 1. done;
          check "it never runs beside itself" (!runs = 1);
          Eio.Promise.resolve open_ ();
          for _ = 1 to 60 do By_hand.after hand 1. done;
          check "what it has missed meanwhile is done once afterwards" (!runs = 2)));

  (* a server that starts anew does not do once more what has been done today *)
  let ran = ref 0 in
  Eio_main.run (fun _env ->
      Eio.Switch.run @@ fun sw ->
      D.set_switch sw;
      let server_from hour ~hours =
        S.reset ();
        S.every 86400. ~name:"daily" (fun () -> incr ran);
        Eio.Switch.run @@ fun sw ->
        let hand = By_hand.make (day 12 +. (hour *. 3600.)) in
        S.start ~sw ~clock:(By_hand.clock hand);
        for _ = 1 to hours * 6 do By_hand.after hand 600. done
      in
      server_from 1. ~hours:5;
      server_from 7. ~hours:5;
      check "a daily job runs once a day, also if the server starts anew" (!ran = 1);
      server_from 25. ~hours:1;
      check "and once more on the next one" (!ran = 2));

  (* run_due: one pass over the app's own claim collection with a frozen now (what an app test calls) *)
  S.reset ();
  let seen = ref [] in
  S.cron "0 7 * * *" ~name:"digest" (fun () -> seen := S.now () :: !seen);
  Eio_main.run (fun _env ->
      Eio.Switch.run (fun sw ->
          D.set_switch sw;
          S.run_due ~now:(day 2 +. 25200.);
          S.run_due ~now:(day 2 +. 25230.);
          S.run_due ~now:(day 2 +. 28800.)));
  check "run_due runs a due job once per slot, at its tick's time" (!seen = [ day 2 +. 25200. ]);

  (* as_of: a block replayed at a moment sees it — nested, restored after, and (under Eio) per fiber: a
     pinned fiber that yields never lends its time to a sibling served meanwhile *)
  check "as_of pins now for its block (plain)" (S.as_of (day 3) S.now = day 3);
  check "as_of nests and restores" (S.as_of (day 3) (fun () -> (S.as_of (day 4) S.now, S.now ())) = (day 4, day 3));
  check "after as_of, now is the wall clock again" (abs_float (S.now () -. Unix.gettimeofday ()) < 5.);
  let sibling = ref 0. and inner = ref 0. in
  Eio_main.run (fun _env ->
      Eio.Fiber.both
        (fun () -> S.as_of (day 5) (fun () -> Eio.Fiber.yield (); Eio.Fiber.yield (); inner := S.now ()))
        (fun () -> Eio.Fiber.yield (); sibling := S.now ()));
  check "a pinned fiber's time stays its own across yields" (!inner = day 5);
  check "a sibling fiber meanwhile sees the wall clock" (abs_float (!sibling -. Unix.gettimeofday ()) < 5.);
  let forked = ref 0. in
  Eio_main.run (fun _env -> S.as_of (day 6) (fun () -> Eio.Fiber.both (fun () -> forked := S.now ()) ignore));
  check "a fiber forked inside as_of inherits the moment" (!forked = day 6);

  Printf.printf "all schedule tests passed\n%!"
