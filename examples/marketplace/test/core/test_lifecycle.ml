(* A listing's whole life on the embedded engine (burrow — what `fennec dev` and a single-box deploy run),
   with TIME AS AN ARGUMENT: the cron jobs are driven through Schedule.run_due at chosen instants, so the
   30-day boundary is exact and nothing sleeps. [DH_TEST_URL=:memory:] runs the same story in memory. *)

let dir = Filename.concat (Filename.get_temp_dir_name ()) (Printf.sprintf "dh-lifecycle-%d" (Unix.getpid ()))
let () = Unix.putenv "MONGO_URL" (Option.value (Sys.getenv_opt "DH_TEST_URL") ~default:("burrow://" ^ dir))
let () = Unix.putenv "FENNEC_ACCOUNTS_SECRET" "denhunt-lifecycle-test-secret-0123456789"

module Pulse = Fennec_pulse_app
module Accounts = Fennec.Accounts
module Mail = Fennec.Mail
module T = Transitions

let check msg c = if c then Printf.printf "  ok: %s\n%!" msg else (Printf.printf "  FAIL: %s\n%!" msg; exit 1)

let raises f = match f () with _ -> None | exception e -> Some e

let contains hay needle =
  let n = String.length needle and h = String.length hay in
  let rec go i = i + n <= h && (String.sub hay i n = needle || go (i + 1)) in
  go 0

let day = 86_400.

(* 03:00 / 07:00 UTC on the [n]th day after the midnight [base] — when the cron jobs fire *)
let at base n hour = base +. (float_of_int n *. day) +. (float_of_int hour *. 3600.)

let () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  Mirage_crypto_rng_unix.use_default ();
  (* the boot Fennec.serve runs: the data layer on this switch, accounts with the app's policy *)
  Pulse.install ();
  Fennec_mongo_dynamic.boot ~sw ~net:(Eio.Stdenv.net env) ();
  Accounts.start ~config:{ Accounts.defaults with rbac = Some Access.policy } ();
  Accounts.boot ();
  Wiring.link ();
  let transport, sent = Mail.capture () in
  Mail.set_transport transport;
  let mails_to who = List.filter (fun (m : Mail.t) -> List.exists (fun a -> Mail.Address.email a = who) m.to_) (sent ()) in
  let subjects who = List.map (fun (m : Mail.t) -> m.subject) (mails_to who) in

  let acc = Accounts.current () in
  let person name email role =
    match Accounts.create_user acc ~username:name ~email ~password:"open-sesame" () with
    | Ok u -> ignore (Accounts.grant_role acc u.id role); u.id
    | Error e -> failwith (Accounts.string_of_error e)
  in
  let boss = person "oasis" "hiring@oasis.example" Access.employer in
  let rival = person "dunes" "jobs@dunes.example" Access.employer in
  let rumi = person "rumi" "rumi@dunes.example" Access.seeker in
  let warden = person "warden" "warden@denhunt.example" Access.moderator in
  let org = Orgs.open_ (boss, "Oasis Works", "hiring@oasis.example") in
  ignore (Orgs.open_ (rival, "Dune & Daughters", "jobs@dunes.example"));
  check "joining twice keeps the one org" ((Orgs.open_ (boss, "Again", "x@y.example")).id = org.id);

  let draft title =
    { Posting.title; summary = "Guard the east well."; description = "Dusk to dawn."; region = Listing.Oasis;
      den_type = Listing.Full_time; remote = false; salary_min = 38_000; salary_max = 46_000 }
  in

  (* ── posting: never live directly; a daily limit per account ───────────────────────────────────── *)
  let l = Posting.create (boss, draft "Night watch", true) in
  check "a new den is pending review, never live" (l.status = Pending && l.published_at = 0.);
  check "its trail records the draft and the submit, by its employer"
    (List.map (fun (e : Listing.Event.t) -> (e.status, e.who)) l.history = [ (Draft, "oasis"); (Pending, "oasis") ]);
  check "a seeker cannot post" (raises (fun () -> Posting.create (rumi, draft "x", false)) = Some Posting.No_org);
  for i = 2 to Posting.daily_limit do ignore (Posting.create (boss, draft (Printf.sprintf "Den %d" i), false)) done;
  check "the sixth den of the day is refused" (raises (fun () -> Posting.create (boss, draft "One more", false)) = Some Posting.Too_many_today);

  (* ── the guarded door ─────────────────────────────────────────────────────────────────────────── *)
  let id = l.id in
  check "the employer cannot approve their own den" (raises (fun () -> T.move (T.User boss, id, T.Approve, "")) = Some (T.Forbidden T.Approve));
  check "a seeker cannot approve" (raises (fun () -> T.move (T.User rumi, id, T.Approve, "")) = Some (T.Forbidden T.Approve));
  check "another employer cannot withdraw it" (raises (fun () -> T.move (T.User rival, id, T.Withdraw, "")) = Some (T.Forbidden T.Withdraw));
  check "a pending den cannot be filled" (raises (fun () -> T.move (T.User boss, id, T.Fill, "")) = Some (T.Illegal (Pending, T.Fill)));
  check "sending back needs a reason" (raises (fun () -> T.move (T.User warden, id, T.Reject, "  ")) = Some T.Reason_required);
  let l = T.move (T.User warden, id, T.Reject, "Say what the lantern costs") in
  check "sent back: rejected, the reason kept" (l.status = Rejected && l.reason = "Say what the lantern costs");
  check "the employer was emailed the reason"
    (List.exists (fun (m : Mail.t) -> contains m.subject "needs changes" && contains (Option.value m.text ~default:"") "lantern costs")
       (mails_to "hiring@oasis.example"));
  let l = Posting.update (boss, id, { (draft "Night watch") with summary = "Guard the east well; lantern on us." }, true) in
  check "edited and resubmitted" (l.status = Pending && l.summary = "Guard the east well; lantern on us.");
  let l = T.move (T.User warden, id, T.Approve, "") in
  check "approved: live, published now" (l.status = Published && l.published_at > 0.);
  check "approval emailed" (List.mem "“Night watch” is live" (subjects "hiring@oasis.example"));
  check "a second approve is refused by the table (stale button)" (raises (fun () -> T.move (T.User warden, id, T.Approve, "")) = Some (T.Illegal (Published, T.Approve)));
  check "a live den's text is frozen" (raises (fun () -> Posting.update (boss, id, draft "x", false)) = Some Posting.Not_editable);
  check "the trail names every hand"
    (List.map (fun (e : Listing.Event.t) -> e.who) l.history = [ "oasis"; "oasis"; "warden"; "oasis"; "warden" ]);

  (* ── search sees it ────────────────────────────────────────────────────────────────────────────── *)
  check "search finds it by region and words"
    (List.map (fun (x : Listing.t) -> x.id) (Finder.run { Finder.empty with region = Some Oasis; q = "east WELL" }) = [ id ]);
  check "a floor above its band hides it" (Finder.run { Finder.empty with min_k = Some 60 } = []);
  check "the facets count it" (List.assoc Listing.Oasis (Finder.facets Finder.empty).regions = 1);

  (* ── applying with a CV ───────────────────────────────────────────────────────────────────────── *)
  let pdf = "%PDF-1.7\nRumi, den keeper. Six seasons at the west well.\n%%EOF" in
  let form = { Applying.uid = rumi; slug = l.slug; name = "Rumi"; email = "rumi@dunes.example"; note = "I know wells.";
               cv = { filename = "C:\\cvs\\rumi.pdf"; content_type = "application/pdf"; data = pdf } } in
  let _, a = Applying.apply form in
  check "the application is stored with a clean CV name" (a.cv_name = "rumi.pdf" && a.cv_size = String.length pdf && a.org = org.id);
  check "applying twice is refused" (raises (fun () -> Applying.apply form) = Some Applying.Already_applied);
  check "a lying CV never reaches storage"
    (raises (fun () -> Applying.apply { form with uid = warden; cv = { form.cv with data = "MZ not a pdf" } })
     = Some (Applying.Bad_cv "That file isn't really a PDF or text file."));
  check "the employer gets the CV back, byte for byte"
    (match Applying.cv_for ~uid:boss a.id with Some (_, bytes) -> bytes = pdf | None -> false);
  check "another employer gets nothing" (Applying.cv_for ~uid:rival a.id = None);
  check "the applicant themself gets nothing back from the employer route" (Applying.cv_for ~uid:rumi a.id = None);
  check "the employer was told, by email" (List.mem "New application: Night watch" (subjects "hiring@oasis.example"));

  (* ── reports ──────────────────────────────────────────────────────────────────────────────────── *)
  let r1 = Reports.file (l.slug, Report.Wrong_info, "salary seems off", rumi) in
  let r2 = Reports.file (l.slug, Report.Scam, "again", rumi) in
  ignore (Reports.file (l.slug, Report.Scam, "", ""));
  check "one open report per reporter (a repeat is absorbed); guests may report" (r1.id = r2.id && List.length (Reports.open_on id) = 2);
  check "the queue shows the den with its reports" (match Reports.queue () with [ (x, rs) ] -> x.id = id && List.length rs = 2 | _ -> false);
  check "only a moderator dismisses" (raises (fun () -> Reports.dismiss (boss, id)) <> None);
  Reports.dismiss (warden, id);
  check "dismissed: the den stays up, the queue is empty" (Reports.queue () = [] && (Option.get (Listing.find_one Listing.([%q id = id]))).status = Published);
  check "a draft cannot be reported" (raises (fun () -> Reports.file ((List.hd (Listing.where Listing.([%q status = Draft]))).slug, Report.Other, "", "")) = Some Reports.Not_reportable);

  (* ── the expiry clock: time as an argument ────────────────────────────────────────────────────── *)
  let base = 1_767_225_600. (* 2026-01-01 00:00 UTC *) in
  let l = Listing.save { (Option.get (Listing.find_one Listing.([%q id = id]))) with published_at = base } in
  Expiry.sweep ~now:(base +. Listing.reminder_at -. 1.);
  check "26 d 23:59:59 — no reminder yet" (not (Option.get (Listing.find_one Listing.([%q id = id]))).renew_mailed);
  let reminders () = List.length (List.filter (fun s -> contains s "expires in 3 days") (subjects "hiring@oasis.example")) in
  Pulse.Schedule.run_due ~now:(at base 27 3);
  check "day 27, 03:00 — the cron mails ONE renew reminder" (reminders () = 1);
  Pulse.Schedule.run_due ~now:(at base 28 3);
  check "day 28 — no second reminder" (reminders () = 1);
  Expiry.sweep ~now:(base +. Listing.lifetime -. 1.);
  check "29 d 23:59:59 — still live" ((Option.get (Listing.find_one Listing.([%q id = id]))).status = Published);
  Pulse.Schedule.run_due ~now:(at base 30 3);
  let l' = Option.get (Listing.find_one Listing.([%q id = id])) in
  check "day 30, 03:00 — the cron expired it, as the system" (l'.status = Expired && (List.nth l'.history (List.length l'.history - 1)).who = "Denhunt");
  check "the expiry was emailed" (List.mem "“Night watch” has expired" (subjects "hiring@oasis.example"));
  check "an expired den is off the board" (Finder.run Finder.empty = []);
  let l' = T.move (T.User boss, id, T.Renew, "") in
  check "renewed: live again, the reminder re-armed" (l'.status = Published && (not l'.renew_mailed) && l'.published_at > base);
  ignore l;

  (* ── the daily digest: new matches only, at most one email a day ─────────────────────────────── *)
  let saved = Alerts.save (rumi, { Finder.empty with region = Some Oasis }) in
  check "saving the same search twice keeps one" ((Alerts.save (rumi, { Finder.empty with region = Some Oasis })).id = saved.id);
  check "a saved search is labelled in words" (saved.label = "Oasis towns" && saved.query = "region=oasis");
  let fresh title = let x = Posting.create (rival, { (draft title) with summary = "New." }, true) in T.move (T.User warden, x.id, T.Approve, "") in
  ignore (Posting.create (rival, { (draft "Wadi cook") with region = Wadi }, true));
  let cook = fresh "Oasis cook" in
  let now = Unix.gettimeofday () in
  let seven = Float.of_int (int_of_float (now /. day) + 1) *. day +. (7. *. 3600.) in
  let digests () = List.filter (fun s -> contains s "new den") (subjects "rumi@dunes.example") in
  Pulse.Schedule.run_due ~now:seven;
  check "07:00 — one digest, with the new match"
    (match mails_to "rumi@dunes.example" with
     | [ m ] -> m.subject = "1 new den for your searches" && contains (Option.value m.text ~default:"") cook.title
     | _ -> false);
  (* published half an hour after that digest went out *)
  let baker = fresh "Oasis baker" in
  ignore (Listing.save { baker with published_at = seven +. 1800. });
  Alerts.digest_at ~now:(seven +. 3600.);
  check "a second run the same day sends nothing (once a day at most)" (List.length (digests ()) = 1);
  Pulse.Schedule.run_due ~now:(seven +. day);
  check "the next morning: only what is new since"
    (match List.rev (mails_to "rumi@dunes.example") with
     | m :: _ -> let t = Option.value m.text ~default:"" in List.length (digests ()) = 2 && contains t "Oasis baker" && not (contains t "Oasis cook")
     | [] -> false);
  Pulse.Schedule.run_due ~now:(seven +. (2. *. day));
  check "a morning with nothing new sends nothing" (List.length (digests ()) = 2);
  Alerts.forget (rumi, saved.id);
  check "a forgotten search is gone" (Saved_search.where Saved_search.([%q user = rumi]) = []);

  print_endline "lifecycle: OK"
