(* The book's whole life on the embedded engine (burrow — what `fennec dev` and a single-box deploy run),
   every scene set on its own day with Schedule.as_of, and the morning nudge driven through
   Schedule.run_due at a chosen 07:00: who may see and do what (a den outside your patch does not exist
   for you), the timeline as reactions, the bulk handover, the stale-deal mail (once per silence), the
   import wizard with its undo, and the spreadsheet round trip. [BB_TEST_URL=:memory:] runs the same story
   in memory. *)

let dir = Filename.concat (Filename.get_temp_dir_name ()) (Printf.sprintf "bb-book-%d" (Unix.getpid ()))
let () = Unix.putenv "MONGO_URL" (Option.value (Sys.getenv_opt "BB_TEST_URL") ~default:("burrow://" ^ dir))
let () = Unix.putenv "FENNEC_ACCOUNTS_SECRET" "burrowbook-core-test-secret-0123456789"

module Pulse = Fennec_pulse_app
module Accounts = Fennec.Accounts
module Mail = Fennec.Mail

let check msg c = if c then Printf.printf "  ok: %s\n%!" msg else (Printf.printf "  FAIL: %s\n%!" msg; exit 1)
let raises f = match f () with _ -> None | exception e -> Some e
let hidden f = raises f = Some Fur.Missing
let denied f = match raises f with Some (Fur.Forbidden _) -> true | _ -> false
let invalid_at field f = match raises f with Some (Book.Invalid (f', _)) -> f' = field | _ -> false
let refused f = match raises f with Some (Sheet.Refused _) -> true | _ -> false

let day = Fur.Time.days 1
let hour = 3600.

(* 2026-11-02, a Monday, 09:00 UTC — the book's first morning *)
let t0 = 1793610000.
let on d ?(at = 9.) f = Pulse.Schedule.as_of (t0 +. (d *. day) +. ((at -. 9.) *. hour)) f
let morning d = t0 +. (d *. day) -. (2. *. hour) (* 07:00 that day — the nudge's slot *)

let read_file p = In_channel.with_open_bin p In_channel.input_all

let () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  Mirage_crypto_rng_unix.use_default ();
  Fennec_mongo_dynamic.boot ~sw ~net:(Eio.Stdenv.net env) ();
  Accounts.start () (* the declared setup: workflows/access.ml *);
  Accounts.boot ();
  let transport, sent = Mail.capture () in
  Mail.set_transport transport;
  let mails_to who = List.filter (fun (m : Mail.t) -> List.exists (fun a -> Mail.Address.email a = who) m.to_) (sent ()) in

  print_endline "the staff";
  let hire h role = (Staffing.hire (h, h ^ "@burrowbook.example", "open-sesame", role)).id in
  let mara = hire "mara" Staff.Manager and rumi = hire "rumi" Staff.Rep and kit = hire "kit" Staff.Rep and ash = hire "ash" Staff.Viewer in
  check "four staff, three of whom own dens" (Staff.count [] = 4 && List.length (Staffing.owners ()) = 3);

  print_endline "a patch of one's own";
  let thorns, _ = on 0. (fun () -> Book.add_den (mara, "Den of Thorns", "north rim", Den.Warren, "rope; lamps", "+1 555 1000", rumi)) in
  let arch, _ = on 0. ~at:10. (fun () -> Book.add_den (rumi, "Rust Arch", "Red Canyon", Den.Warren, "rope", "", kit)) in
  let cellar, _ = on 0. ~at:11. (fun () -> Book.add_den (kit, "Salt Cellar", "Salt Flats", Den.Colony, "salt", "", "")) in
  check "a manager hands a new den to a rep; the region is matched whatever its case" (thorns.owner = rumi && thorns.region = "North Rim");
  check "a rep's new den is their own, whatever owner they ask for" (arch.owner = rumi && cellar.owner = kit);
  check "the den is stamped on the day it was added" (thorns.created_at = t0 && arch.created_at = t0 +. hour);
  check "a viewer adds nothing" (denied (fun () -> Book.add_den (ash, "Owl Crag", "North Rim", Den.Burrow, "", "", "")));
  check "refusals name their field"
    (invalid_at "name" (fun () -> Book.add_den (mara, "den of thorns", "North Rim", Den.Burrow, "", "", rumi))
     && invalid_at "region" (fun () -> Book.add_den (mara, "Owl Crag", "Moon Basin", Den.Burrow, "", "", rumi))
     && invalid_at "owner" (fun () -> Book.add_den (mara, "Owl Crag", "North Rim", Den.Burrow, "", "", ash))
     && invalid_at "name" (fun () -> Book.add_den (mara, "   ", "North Rim", Den.Burrow, "", "", rumi)));
  let sees uid = List.map (fun (d : Den.t) -> d.name) (Den.where ~sort:Den.([%sort name asc]) (Access.visible uid)) in
  check "a rep sees their own patch" (sees rumi = [ "Den of Thorns"; "Rust Arch" ] && sees kit = [ "Salt Cellar" ]);
  check "a manager and a viewer read the whole book" (List.length (sees mara) = 3 && List.length (sees ash) = 3);
  check "another rep's den does not exist for you — reading it or writing to it"
    (hidden (fun () -> Access.den ~uid:kit thorns.id) && hidden (fun () -> Book.add_note (kit, thorns.id, "hi"))
     && hidden (fun () -> Book.add_deal (kit, thorns.id, "Rope", 10)));
  check "a viewer reads any den but writes to none" (Access.den ~uid:ash thorns.id = Access.den ~uid:mara thorns.id && denied (fun () -> Book.add_note (ash, thorns.id, "hi")));

  print_endline "deals and the timeline";
  let oil, _ = on 1. (fun () -> Book.add_deal (rumi, thorns.id, "Lamp oil, winter run", 4000)) in
  let _ = on 3. (fun () -> Book.move_deal (rumi, oil.id, Deal.Visited)) in
  let fox = on 3. ~at:10. (fun () -> Book.add_fox (rumi, thorns.id, "Iska Vell", "iska@thorns.example", "Quartermaster")) in
  let _ = on 4. (fun () -> Book.add_note (rumi, thorns.id, "Wants the **winter** oil early")) in
  check "a deal belongs to its den's owner" (oil.owner = rumi && oil.den_name = "Den of Thorns");
  check "a note touches the den's open deals"
    (match Deal.find_one Deal.([%q id = oil.id]) with Some d -> d.touched_at = t0 +. (4. *. day) && d.stage = Visited | None -> false);
  check "the fox is at the den" (fox.den = thorns.id && Fox.count Fox.([%q den = thorns.id]) = 1);
  let timeline den = List.map (fun (e : Entry.t) -> (e.kind, e.at)) (Entry.where ~sort:Entry.([%sort at asc]) Entry.([%q den = den])) in
  check "the timeline tells it, each line at the moment it happened"
    (timeline thorns.id
     = [ (Entry.Created, t0); (Entry.Stage, t0 +. day); (Entry.Stage, t0 +. (3. *. day)); (Entry.Note, t0 +. (4. *. day)) ]);

  print_endline "the handover";
  let rope, _ = on 5. (fun () -> Book.add_deal (rumi, arch.id, "Rope & pitons", 900)) in
  let pell = on 5. (fun () -> Book.add_fox (rumi, arch.id, "Pell", "pell@rustarch.example", "Buyer")) in
  check "a fox is its den's owner's" (pell.owner = rumi);
  let _ = on 6. (fun () -> Book.move_deal (rumi, rope.id, Deal.Won)) in
  check "a rep hands nothing over" (denied (fun () -> Book.reassign (rumi, [ arch.id ], "", kit)));
  check "nor to a viewer" (invalid_at "to" (fun () -> Book.reassign (mara, [ arch.id ], "", ash)));
  let moved = on 7. (fun () -> Book.reassign (mara, [], "region=red-canyon&owner=all", kit)) in
  check "'all matching' is the view the server finds now" (List.map (fun (h : Book.handover) -> h.den.name) moved = [ "Rust Arch" ]);
  check "the den goes with ALL its deals — the won one too"
    (List.for_all (fun (d : Deal.t) -> d.owner = kit && d.owner_handle = "kit") (Deal.where Deal.([%q den = arch.id])));
  check "and its people go with it" (List.for_all (fun (f : Fox.t) -> f.owner = kit) (Fox.where Fox.([%q den = arch.id])));
  check "and now it's in the other patch" (sees kit = [ "Rust Arch"; "Salt Cellar" ] && sees rumi = [ "Den of Thorns" ]);
  check "a den already theirs isn't handed over again" (on 7. (fun () -> Book.reassign (mara, [ arch.id ], "", kit)) = []);
  check "the timeline says who handed it to whom" (List.exists (fun (k, at) -> k = Entry.Assign && at = t0 +. (7. *. day)) (timeline arch.id));

  print_endline "the morning nudge";
  Pulse.Schedule.run_due ~now:(morning 17.);
  check "13 days quiet: no mail" (mails_to "rumi@burrowbook.example" = []);
  Pulse.Schedule.run_due ~now:(morning 19.);
  (match mails_to "rumi@burrowbook.example" with
   | [ m ] ->
     check "15 days quiet: one mail at 07:00, naming the deal" (m.subject = "A deal has gone quiet" && Fennec_hunt_unit.str_contains (Option.value m.text ~default:"") "Lamp oil, winter run")
   | ms -> check (Printf.sprintf "15 days quiet: one mail (got %d)" (List.length ms)) false);
  check "a won deal never nags, nor does a rep with nothing quiet" (mails_to "kit@burrowbook.example" = []);
  check "the timeline notes the nudge" (List.exists (fun (k, at) -> k = Entry.Nudge && at = morning 19.) (timeline thorns.id));
  Pulse.Schedule.run_due ~now:(morning 20.);
  Pulse.Schedule.run_due ~now:(morning 26.);
  check "never twice for the same silence" (List.length (mails_to "rumi@burrowbook.example") = 1);
  let _ = on 27. (fun () -> Book.add_note (rumi, thorns.id, "Called — they'll decide in spring")) in
  Pulse.Schedule.run_due ~now:(morning 40.);
  check "a touch makes it fresh: 13 days after it, no mail" (List.length (mails_to "rumi@burrowbook.example") = 1);
  Pulse.Schedule.run_due ~now:(morning 42.);
  check "past 14 days of the new silence, one more" (List.length (mails_to "rumi@burrowbook.example") = 2);

  print_endline "the import wizard";
  let legacy = read_file "legacy.csv" in
  check "only a manager imports" (denied (fun () -> Sheet.stage_import (rumi, "legacy.csv", legacy)));
  check "an empty file is refused up front" (refused (fun () -> Sheet.stage_import (mara, "empty.csv", "  \n")));
  let dens_before = Den.count [] in
  let b = on 43. (fun () -> Sheet.stage_import (mara, "legacy.csv", legacy)) in
  check "staging writes nothing to the book" (Den.count [] = dens_before && b.status = Import_batch.Draft);
  (match Sheet.judge ~uid:mara ~batch:b with
   | Ok p ->
     check "the preview: 4 ready, 6 refused, 1 blank, and the column it doesn't read"
       (p.ready = 4 && p.refused = 6 && p.blank = 1 && p.ignored = [ "fax" ]);
     check "a refusal names the column"
       (List.exists
          (fun (r : Sheet.row) -> match r.outcome with Refused cs -> List.mem_assoc "email" cs | _ -> false)
          p.rows)
   | Error why -> check ("the preview reads the file: " ^ why) false);
  let b, landed = on 43. ~at:10. (fun () -> Sheet.apply_import (mara, b.id)) in
  check "confirm lands every ready row, stamped with the batch"
    (List.length landed = 4 && b.dens = 4 && b.status = Applied && Den.count Den.([%q batch = b.id]) = 4 && Den.count [] = dens_before + 4);
  check "confirming twice is refused" (refused (fun () -> Sheet.apply_import (mara, b.id)));
  let imported = List.hd landed in
  let _ = on 44. (fun () -> Book.add_deal (mara, imported.id, "Spice crate", 300)) in
  let b = on 45. (fun () -> Sheet.undo_import (mara, b.id)) in
  check "undo takes the batch back out — its dens and what was added to them since"
    (b.status = Undone && Den.count [] = dens_before && Deal.count Deal.([%q den = imported.id]) = 0
     && Fox.count Fox.([%q den = imported.id]) = 0 && Entry.count Entry.([%q den = imported.id]) = 0);
  check "undoing twice is refused" (refused (fun () -> Sheet.undo_import (mara, b.id)));

  print_endline "the spreadsheet round trip";
  let _ = on 46. (fun () -> Book.add_den (mara, "=HYPERLINK(\"x\")", "Dune Sea", Den.Burrow, "", "", kit)) in
  let export () =
    let dens = View.Dens.all ~me:mara ~default:"all" View.empty (Den.where []) in
    Sheet.export ~foxes_of:(fun den -> Fox.where ~sort:Fox.([%sort name asc]) Fox.([%q den = den])) dens
  in
  let before = export () in
  check "a formula-looking name leaves neutralized" (Fennec_hunt_unit.str_contains before "'=HYPERLINK");
  Pulse.transaction (fun () ->
      List.iter (fun (d : Den.t) -> ignore (Den.delete d)) (Den.where []);
      ignore (Pulse.remove Fox.collection ~where:[]));
  check "the book is wiped" (Den.count [] = 0);
  let b = on 47. (fun () -> Sheet.stage_import (mara, "burrowbook-dens.csv", before)) in
  let b, _ = on 47. (fun () -> Sheet.apply_import (mara, b.id)) in
  check "the export imports whole" (b.dens = 4 && Den.count [] = 4);
  check "exported again, it is the same file, byte for byte" (export () = before);
  print_endline "all book tests passed"
