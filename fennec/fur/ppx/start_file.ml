open Ppxlib
open Fur_ppx_rules
open Ast_builder.Default

let refuse loc format = Location.raise_errorf ~loc ("fennec: " ^^ format)

type how = { background : bool; by_hand : bool; compatible : bool }

(** [let%migration "2026-12-26" = Fennec.Migration.each "products" in_cents] converts old records after a model change: rename a field of
    existing documents, change its type, backfill a new one, write the first data of a collection. The only one in its file of migrations/, it runs
    once per database, before the first request, in the order of the dates; one server runs it and the others wait; it is one transaction. With
    [let%migration[@background]] it goes in portions beside the server, for what takes longer than seconds; with [[@by_hand]] only by
    [./shop run prices_in_cents], a repair; and [[@compatible]] says that the version before can live with it. *)
let is_migration = function "migration" -> true | _ -> false

(** [let%ensure "the plans" = List.iter (fun plan -> ignore (Pulse.save Plan.collection plan)) plans] inserts reference data on boot, and default
    records that belong to the code. In a file of migrations/; it runs at each start, after the migrations, so it saves what should be there. *)
let is_ensure = function "ensure" -> true | _ -> false

let example = {|let%migration "2026-12-26" = Fennec.Migration.each "products" in_cents|}

let named ~loc ~what = function
  | PStr [ { pstr_desc = Pstr_value (Nonrecursive, [ ({ pvb_pat = { ppat_desc = Ppat_constant (Pconst_string (name, _, _)); _ }; _ } as vb) ]); _ } ] -> (name, vb)
  | _ -> refuse loc "%s" what

let is_a_date text =
  match Scanf.sscanf text "%4d-%2d-%2d%s@\n" (fun year month day rest -> (year, month, day, rest)) with
  | year, month, day, rest ->
    String.length text = 10 + String.length rest && year > 2000 && month >= 1 && month <= 12 && day >= 1 && day <= 31
    && (rest = "" || (String.length rest = 6 && match Scanf.sscanf rest " %2d:%2d%!" (fun h m -> h < 24 && m < 60) with ok -> ok | exception _ -> false))
  | exception _ -> false

let%test "a date, with the time if there are two on one day" =
  List.for_all is_a_date [ "2026-12-26"; "2026-12-26 09:30" ] && not (List.exists is_a_date [ "26.12.2026"; "2026-13-01"; "2026-1-2"; "2026-12-26 9:30"; "2026-12-26 25:00"; "prices"; "" ])

let how_of vb =
  List.fold_left
    (fun how attribute ->
      match attribute.attr_name.txt with
      | "background" -> { how with background = true }
      | "by_hand" -> { how with by_hand = true }
      | "compatible" -> { how with compatible = true }
      | "ocaml.doc" | "doc" -> how
      | other -> refuse attribute.attr_loc "a migration has no [@%s]. There are [@background], [@by_hand] and [@compatible]: let%%migration[@background] \"2026-12-26\" = …" other)
    { background = false; by_hand = false; compatible = false } vb.pvb_attributes

(* what the file says, without its tests and its comments *)
let written str =
  let says item = match item.pstr_desc with Pstr_extension (({ txt; _ }, _), _) -> is_migration txt || is_ensure txt | _ -> true in
  Digest.to_hex (Digest.string (Pprintast.string_of_structure (List.filter says str)))

let migration ~file str =
  let written = lazy (written str) and seen = ref None and ensures = ref false in
  let item item =
    match item.pstr_desc with
    | Pstr_extension (({ txt; loc }, payload), _) when is_migration txt ->
      let date, vb = named ~loc ~what:("a migration has its date for a name, and is called as its file: " ^ example) payload in
      if not (is_a_date date) then refuse vb.pvb_pat.ppat_loc "%S is no date. Migrations run in the order of theirs: %s" date example;
      if !seen <> None then refuse loc "a migration is called as its file, so there is one in each. Give this one a file of its own";
      seen := Some ();
      let how = how_of vb in
      if how.background && how.by_hand then refuse loc "it runs beside the server or by hand: say one of them";
      let kind = pexp_construct ~loc { txt = Ldot (Ldot (Lident "Fennec_pulse_workflow", "Migration"), if how.background then "In_the_background" else if how.by_hand then "By_hand" else "At_start"); loc } None in
      [%stri
        let () =
          Fennec_pulse_workflow.Migration.register ~date:[%e estring ~loc date] ~file:[%e estring ~loc file] ~written:[%e estring ~loc (Lazy.force written)] ~how:[%e kind]
            ~compatible:[%e ebool ~loc how.compatible] (fun () -> [%e vb.pvb_expr])]
    | Pstr_extension (({ txt; loc }, payload), _) when is_ensure txt ->
      let what, vb = named ~loc ~what:"say what is made sure of: let%ensure \"the plans\" = List.iter save plans" payload in
      ensures := true;
      [%stri let () = Fennec_pulse_workflow.Migration.ensure ~file:[%e estring ~loc file] [%e estring ~loc what] (fun () -> [%e vb.pvb_expr])]
    | _ -> item
  in
  let lowered = List.map item str in
  (match str with
  | first :: _ when !seen = None && not !ensures ->
    refuse first.pstr_loc "nothing in here runs. A file of migrations/ has %s, or let%%ensure \"the plans\" = … for data that belongs to the code" example
  | _ -> ());
  lowered

(** [let seed () = List.iter (fun article -> ignore (Article.create article)) articles] fills an empty database with demo data: sample rows and
    dev accounts. In a file of seed/; once, in development and for each test, through your own workflows.
    [fennec clean --db] begins anew. A release has nothing of it: what production needs at first is a [let%migration]. *)
let seed ~file str =
  let defines_seed item = Tree.defines "seed" item in
  match (List.find_opt defines_seed str, str) with
  | Some { pstr_loc = loc; _ }, _ -> str @ [ [%stri let () = Fennec_pulse_workflow.Seed.register ~file:[%e estring ~loc file] seed] ]
  | None, first :: _ -> refuse first.pstr_loc "nothing in here runs. A file of seed/ has `let seed () = …`, which fills an empty database of development, or of a test"
  | None, [] -> []

let refuse_elsewhere str =
  List.iter
    (fun item ->
      match item.pstr_desc with
      | Pstr_extension (({ txt; loc }, _), _) when is_migration txt || is_ensure txt -> refuse loc "`let%%%s` stands in a file of migrations/, which runs when the server starts" txt
      | _ -> ())
    str

let%fixture of_ lower text =
  match Pprintast.string_of_structure (lower (Parse.implementation (Lexing.from_string text))) with
  | text -> text
  | exception exn -> ( match Location.Error.of_exn exn with Some e -> Location.Error.message e | None -> raise exn)

let%test_unit "a migration is registered under the name of its file" =
  let has part text = Hunt_unit.contains (of_ (migration ~file:"migrations/in_cents.ml") text) part in
  Hunt_unit.check "at the start" (has "~how:Fennec_pulse_workflow.Migration.At_start" {|let%migration "2026-12-26" = f ()|});
  Hunt_unit.check "beside" (has "In_the_background ~compatible:true" {|let%migration[@background][@compatible] "2026-12-26" = f ()|});
  Hunt_unit.check "sure of" (has {|"the plans"|} {|let%ensure "the plans" = f ()|});
  Hunt_unit.check "no date" (has "is no date" {|let%migration "prices" = f ()|});
  Hunt_unit.check "two" (has "a file of its own" {|let%migration "2026-12-26" = f () let%migration "2026-12-27" = f ()|});
  Hunt_unit.check "another word" (has "[@later]" {|let%migration[@later] "2026-12-26" = f ()|});
  Hunt_unit.check "none" (has "nothing in here runs" "let f () = ()")

let%test "a seed runs, and a file without one is told" =
  let of_ = of_ (seed ~file:"seed/demo.ml") in
  Hunt_unit.contains (of_ "let seed () = ()") "Seed.register" && Hunt_unit.contains (of_ "let sede () = ()") "nothing in here runs" && of_ "" = ""
