(* The stale-deal nudge through the REAL `fennec dev` and the app's own console on the same database — the
   thing no request can show: TIME. The console fires the 07:00 cron at a chosen morning, exactly as the
   resident scheduler would; the reaction writes each owner's mail to the durable outbox in the console
   process and the DEV SERVER's worker delivers it to its mailbox — so the mailbox is proof of the whole
   cross-process path. The demo book has four open deals quiet for over two weeks (seed/demo.ml). *)

module S = Fennec_hunt.System

let contains = Fennec_hunt_unit.str_contains

(* dev port model: gateway 4000, then the one endpoint, book, on 4001 (the mailbox lives there) *)
let book = 4001

(* the next 07:00 UTC after [t] — the slot of the [@cron "0 7 * * *"] nudge *)
let next_7am t =
  let day = 86_400. in
  let today = Float.of_int (Float.to_int (t /. day)) *. day +. (7. *. 3600.) in
  if today > t then today else today +. day

let count_of s sub =
  let n = String.length sub and m = String.length s in
  let rec go i acc = if i + n > m then acc else if String.sub s i n = sub then go (i + n) (acc + 1) else go (i + 1) acc in
  if n = 0 then 0 else go 0 0

let mailbox () = (S.request book "/_fennec/mailbox/messages.json").S.body
let nudge_mails () = count_of (mailbox ()) "gone quiet\""
let run_due sb at = ignore (S.console sb (Printf.sprintf "Fennec_pulse_app.Schedule.run_due ~now:%.1f" at))
let outbox_empty sb =
  contains (S.console sb {|let module D = Fennec_mongo_dynamic.Dynamic in D.count (D.collection ~name:"_fennec_outbox" ()) (Bson.Document [])|}) "= 0"
let nudge_lines sb = S.console sb {|List.length (Entry.where Entry.([%q kind = Nudge]))|}

let%system "the morning nudge: one mail per owner with quiet deals, and never twice for the same silence" = fun sb ->
  let dev = S.dev sb in
  S.wait_ready dev ~port:book ~timeout:180.0 ();
  S.wait_until ~timeout:30.0 (fun () -> contains (S.console sb "Den.count []") "= 36");
  let morning = next_7am (Unix.gettimeofday ()) in

  run_due sb morning;
  S.wait_until ~timeout:15.0 (fun () -> outbox_empty sb && nudge_mails () > 0);
  let box = mailbox () in
  S.check "the four quiet deals are each in a mail, once" (count_of box "quiet 1" + count_of box "quiet 2" = 4);
  S.check "a mail links its deals' dens" (contains box "/dens/");
  S.check "each nudged deal says so on its den's timeline" (contains (nudge_lines sb) "= 4");

  (* the next morning: the same deals are still quiet, but they were nudged — nothing new *)
  let sent = nudge_mails () in
  run_due sb (morning +. 86_400.);
  S.wait_until ~timeout:15.0 (fun () -> outbox_empty sb);
  S.check "the same silence is never nudged twice" (nudge_mails () = sent && contains (nudge_lines sb) "= 4")
