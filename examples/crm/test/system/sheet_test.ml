(* The spreadsheet, both ways, through the REAL `fennec dev` and the app's console on the same database,
   on the whole demo book (36 dens, their people, deals and timelines):

   - an import and its undo: the dirty legacy sheet lands its four ready rows in one go, and undo takes
     exactly that batch back out — the book afterwards is the book before, to the byte of its export;
   - export fidelity: the book exported, wiped, imported and exported again is the same file. *)

module S = Hunt.System

let book = 4001

let mara = {|(Option.get (Staff.find_one Staff.([%q handle = "mara"]))).id|}

(* the whole book as the manager exports it — and its digest, to compare across console runs *)
let export =
  Printf.sprintf
    {|Sheet.export ~foxes_of:(fun den -> Fox.where ~sort:Fox.([%%sort name asc]) Fox.([%%q den = den])) (View.Dens.all ~me:%s ~default:"all" View.empty (Den.where []))|}
    mara

let digest sb =
  let out = Fennec_e2e.console sb (Printf.sprintf "Digest.to_hex (Digest.string (%s))" export) in
  match String.index_opt out '"' with Some i -> String.sub out (i + 1) 32 | None -> failwith ("no digest: " ^ out)

let legacy () = In_channel.with_open_bin (Filename.concat (Fennec_e2e.app_dir ()) "public/legacy.csv") In_channel.input_all

let%system "an import and its undo; the export round-trips, byte for byte" = fun sb ->
  let dev = Fennec_e2e.dev sb in
  Fennec_e2e.ready dev;
  S.wait_until ~timeout:30.0 (fun () -> S.contains (Fennec_e2e.console sb "Den.count []") "= 36");
  let before = digest sb in

  let landed =
    Fennec_e2e.console sb
      (Printf.sprintf
         {|let m = %s in let b = Sheet.stage_import m "legacy.csv" (%S) in let b, _ = Sheet.apply_import m b.id in (b.dens, Den.count [])|}
         mara (legacy ()))
  in
  S.check "the four ready rows land, at once" (S.contains landed "(4, 40)");
  let undone =
    Fennec_e2e.console sb
      (Printf.sprintf
         {|let b = Option.get (Import_batch.find_one Import_batch.([%%q status = Applied])) in
           let u = Sheet.undo_import (%s) b.id in
           (u.status = Import_batch.Undone, Den.count [], Den.count Den.([%%q batch = b.id]), Fox.count Fox.([%%q batch = b.id]))|}
         mara)
  in
  S.check "undo takes exactly the batch back out" (S.contains undone "(true, 36, 0, 0)");
  S.check "and the book is the book before, to the byte of its export" (digest sb = before);

  let reimported =
    Fennec_e2e.console sb
      (Printf.sprintf
         {|let m = %s and csv = %s in
           Fennec.Pulse.transaction (fun () ->
               List.iter (fun d -> ignore (Den.delete d)) (Den.where []);
               ignore (Fennec.Pulse.remove Fox.collection ~where:[]));
           let empty = Den.count [] in
           let b = Sheet.stage_import m "burrowbook-dens.csv" csv in
           let b, _ = Sheet.apply_import m b.id in
           (empty, b.dens)|}
         mara export)
  in
  S.check "wiped, the export imports whole" (S.contains reimported "(0, 36)");
  S.check "exported again, it is the same file" (digest sb = before)
