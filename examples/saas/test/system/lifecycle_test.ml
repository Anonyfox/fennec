(* Packboard's lifecycle, through the REAL `fennec dev` and the app's own console on the same database —
   the two things no request can show: TIME (the Monday digest is a cron job; the console fires it at a
   chosen Monday, exactly as the resident scheduler would) and the DANGER ZONE's cascade (one workflow
   empties every collection the pack owned and the accounts audit log keeps the record).

   The digest's mail goes the production way: the workflow's reaction writes it to the durable outbox
   in the console process, and the DEV SERVER's outbox worker delivers it to its dev mailbox — so the
   mailbox the suite reads is proof the whole cross-process path works. *)

module S = Fennec_hunt.System

let contains = Fennec_hunt.Unit.str_contains

(* dev port model: gateway 4000, then one port per endpoint in order — web 4001 (the mailbox lives on
   the primary endpoint), app 4002 *)
let web = 4001

(* the first Monday 07:00 UTC after [t] — the slot of the [@cron "0 7 * * 1"] digest *)
let next_monday_7 t =
  let days = Float.to_int (t /. 86_400.) in
  let wday = (days + 4) mod 7 (* 1970-01-01 was a Thursday *) in
  let ahead = match (8 - wday) mod 7 with 0 -> 7 | n -> n in
  float_of_int ((days + ahead) * 86_400) +. (7. *. 3600.)

(* occurrences of [sub] in [s] *)
let count_of s sub =
  let n = String.length sub and m = String.length s in
  let rec go i acc = if i + n > m then acc else if String.sub s i n = sub then go (i + n) (acc + 1) else go (i + 1) acc in
  if n = 0 then 0 else go 0 0

(* the string a console phrase returned: [- : string = "x"] → [x] *)
let string_result out =
  match (String.index_opt out '"', String.rindex_opt out '"') with
  | Some a, Some b when b > a -> String.sub out (a + 1) (b - a - 1)
  | _ -> failwith ("not a string result: " ^ out)

let mailbox () = (S.request web "/_fennec/mailbox/messages.json").S.body

(* the console phrases, against the seeded demo (seed/demo.ml) *)
let crew = {|(List.find (fun (p : Pack.t) -> p.name = "Sandstone Crew") (Pack.all ())).id|}
let outbox_pending = {|let module D = Fennec_mongo_dynamic.Dynamic in D.count (D.collection ~name:"_fennec_outbox" ()) (Bson.Document [])|}

(* how many documents of each named collection carry [field = value] — the raw data layer, under every
   typed model, so the cascade is checked on what is STORED *)
let counts ~field ~value names =
  Printf.sprintf
    {|let module D = Fennec_mongo_dynamic.Dynamic in List.map (fun n -> D.count (D.collection ~name:n ()) (Bson.Document [ (%S, Bson.String %S) ])) [ %s ]|}
    field value (String.concat "; " (List.map (Printf.sprintf "%S") names))

let%system "the Monday digest: fired by the cron at 07:00, one mail per member, none when nothing moved" = fun sb ->
  let dev = S.dev sb in
  S.wait_ready dev ~port:web ~timeout:180.0 ();
  (* the demo is seeded at boot (dev mode); wait for it rather than assume it *)
  S.wait_until ~timeout:30.0 (fun () -> contains (S.console sb "Pack.count []") "= 2");
  let monday = next_monday_7 (Unix.gettimeofday ()) in

  (* 07:00 on the next Monday: the scheduler's own pass at that instant *)
  ignore (S.console sb (Printf.sprintf "Fennec_pulse_app.Schedule.run_due ~now:%.1f" monday));
  (* the console's reaction wrote the mails to the outbox; the dev server's worker sends them *)
  let digests = "Sandstone Crew — your Monday digest" in
  S.wait_until ~timeout:15.0 (fun () -> count_of (mailbox ()) digests >= 3);
  let box = mailbox () in
  S.check "exactly three Sandstone Crew digests" (count_of box digests = 3);
  List.iter
    (fun who -> S.check (who ^ " got the Sandstone Crew digest") (contains box (who ^ "@dens.example")))
    [ "sable"; "rumi"; "kit" ];
  S.check "the digest says what moved, and what is due" (contains box "What moved last week" && contains box "Due this week");
  S.check "the digest names the work" (contains box "Survey the north slope");
  S.check "the bookmark moved to the digest's own time"
    (contains (S.console sb (Printf.sprintf {|(Packs.get %s).digest_at = %.1f|} crew monday)) "true");

  (* a week later, nothing has happened: the job runs and sends nothing *)
  ignore (S.console sb (Printf.sprintf "Fennec_pulse_app.Schedule.run_due ~now:%.1f" (monday +. (7. *. 86_400.))));
  S.wait_until ~timeout:15.0 (fun () -> contains (S.console sb outbox_pending) "= 0");
  S.check "an empty week sends no digest" (count_of (mailbox ()) digests = 3);
  S.check "but the bookmark still moved"
    (contains (S.console sb (Printf.sprintf {|(Packs.get %s).digest_at = %.1f|} crew (monday +. (7. *. 86_400.)))) "true")

let%system "the danger zone: deleting a pack takes everything it owned, and the audit log keeps who did it" = fun sb ->
  let dev = S.dev sb in
  S.wait_ready dev ~port:web ~timeout:180.0 ();
  S.wait_until ~timeout:30.0 (fun () -> contains (S.console sb "Pack.count []") "= 2");
  let id = string_result (S.console sb crew) in
  let owned = [ "cards"; "columns"; "boards"; "activity"; "mates" ] in
  S.check "the crew owns cards, columns, a board, activity and three mates"
    (let out = S.console sb (counts ~field:"pack" ~value:id owned) in
     contains out "[7; 3; 1; " && contains out "; 3]");
  (* the alpha, typing the name, as the danger form does *)
  let sable = {|(match Fennec.Accounts.find_user (Fennec.Accounts.current ()) (Fennec.Accounts.By_username "sable") with Ok (Some u) -> u.id | _ -> "")|} in
  ignore (S.console sb (Printf.sprintf {|ignore (Packs.delete (%s, %S, "Sandstone Crew"))|} sable id));
  S.check "every collection the pack owned is empty"
    (contains (S.console sb (counts ~field:"pack" ~value:id (owned @ [ "presence" ]))) "[0; 0; 0; 0; 0; 0]"
     && contains (S.console sb (counts ~field:"_id" ~value:id [ "packs" ])) "[0]");
  S.check "the org is gone from accounts — no member can open it, no invite joins it"
    (contains (S.console sb (Printf.sprintf {|Fennec.Accounts.find_org (Fennec.Accounts.current ()) %S = None|} id)) "true");
  S.check "the audit log records the deletion, attributed to the alpha"
    (contains
       (S.console sb
          (Printf.sprintf
             {|List.exists (fun (e : Fennec.Accounts.Audit.event) -> List.mem ("action", "delete_org") e.metadata && e.actor = Fennec.Accounts.Audit.User %s) (Fennec.Accounts.audit_log (Fennec.Accounts.current ()) ~org_id:%S ())|}
             sable id))
       "true");
  S.check "the other pack is untouched" (contains (S.console sb "Pack.count []") "= 1");
  S.check "the dev server serves on, beside the console's writes" ((S.request web "/").S.status = 200)
