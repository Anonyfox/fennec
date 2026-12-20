(* The spreadsheet, both ways — what the book looks like as a CSV, one den per row:

     name, region, size, owner, tags, phone, contact, email, title

   (contact / email / title are the den's first fox; tags are "a; b"; owner is a handle). The export
   writes exactly this, and the import reads exactly this, so a book exported, wiped, imported and exported
   again is the same file, byte for byte (test/core/test_book.ml proves it).

   IMPORT is a wizard, honestly: upload → a preview with a verdict per row → confirm → undo.
     - [preview] is pure: it judges every row against the book as it is, naming the COLUMN of each
       problem — a bad email, a region nobody drives to, a den that's already in the book or twice in the
       file, an owner nobody knows — and skips blank rows. Each row's den and fox are validated by their
       own Sift codecs (den.ml, fox.ml), so the importer's rules ARE the app's rules.
     - nothing is written until [apply_import]; it re-judges the stored file (the book may have moved
       since the preview) and writes every ready row in ONE transaction, each den and fox stamped with the
       batch id.
     - [undo_import] takes exactly that batch back out (and anything added to its dens since).
   Only a manager imports. *)

module Pulse = Fennec.Pulse
module Csv = Paw.Csv

let columns = [ "name"; "region"; "size"; "owner"; "tags"; "phone"; "contact"; "email"; "title" ]
let required = [ "name"; "region" ]

(* ── export ──────────────────────────────────────────────────────────────────────────────────────── *)

(* the rows of [dens] (in the order given), each with its first fox — [foxes_of] says who's at a den *)
let export ~(foxes_of : string -> Fox.t list) (dens : Den.t list) : string =
  let row (d : Den.t) =
    let contact, email, title =
      match foxes_of d.id with f :: _ -> (f.name, f.email, f.title) | [] -> ("", "", "")
    in
    [ d.name; d.region; Den.size_slug d.size; d.owner_handle; Den.tags_to_string d.tags; d.phone; contact; email; title ]
  in
  (* bom: Excel reads the accents right; neutralize: a den called "=HYPERLINK(…)" stays text *)
  Csv.to_string ~bom:true ~neutralize:true (columns :: List.map row dens)

(* ── import: the verdicts ────────────────────────────────────────────────────────────────────────── *)

type plan = { den : Den.t; fox : Fox.t option }
type outcome = Ready of plan | Blank | Refused of (string * string) list  (** column, what's wrong *)
type row = { line : int; name : string; outcome : outcome }
type preview = { rows : row list; ready : int; refused : int; blank : int; ignored : string list }

(* a violation in the CSV's words: the column it's in, and what's wrong with THAT cell *)
let complaint ~column ~cell (e : Sift.error) =
  match (column, e.code) with
  | "region", _ -> (column, Printf.sprintf "“%s” isn't a region on the route (%s)" cell (String.concat ", " Region.all))
  | "email", _ when cell <> "" -> (column, Printf.sprintf "“%s” isn't an email address" cell)
  | _ -> (column, e.msg)

let violations codec v ~column_of ~cell_of =
  match Sift.validate codec v with
  | Ok () -> []
  | Error es ->
    List.map (fun (e : Sift.error) -> let column = column_of e.path in complaint ~column ~cell:(cell_of column) e) es

(* [preview ~book ~owner_of ~importer ~batch ~at csv]:
   - [book name] — is there already a den by that name?
   - [owner_of handle] — the owner a handle names ([Error] says why not); an empty owner means [importer]
   - every planned den and fox carries [batch] and [at] *)
let preview ~(book : string -> bool) ~(owner_of : string -> (string * string, string) result) ~(importer : string * string)
    ~(batch : string) ~(at : float) (csv : string) : (preview, string) result =
  (* the export guards formula-looking cells; reading takes exactly that guard back off *)
  match Csv.records ~neutralized:true csv with
  | Error e -> Error (Printf.sprintf "Line %d: %s" e.line e.msg)
  | Ok records -> (
    let header = match Csv.parse csv with Ok (h :: _) -> List.map (fun c -> String.lowercase_ascii (String.trim c)) h | _ -> [] in
    (* a column the importer doesn't know (it would be dropped silently otherwise) *)
    let ignored = List.filter (fun c -> c <> "" && not (List.mem c columns)) header in
    match List.filter (fun c -> not (List.mem c header)) required with
    | _ :: _ as missing ->
      Error
        (Printf.sprintf "The file has no %s column — its first row must name the columns: %s"
           (String.concat " or " (List.map (fun c -> "“" ^ c ^ "”") missing)) (String.concat ", " columns))
    | [] ->
      (* header names match whatever their case was in the file *)
      let cell (r : Csv.record) column =
        String.trim (match List.find_opt (fun (k, _) -> String.lowercase_ascii k = column) r.cells with Some (_, v) -> v | None -> "")
      in
      let seen : (string, int) Hashtbl.t = Hashtbl.create 64 in
      let judge (r : Csv.record) =
        let get = cell r in
        if Csv.is_blank r then { line = r.line; name = ""; outcome = Blank }
        else begin
          let name = get "name" in
          let owner, owner_problem =
            match get "owner" with
            | "" -> (importer, [])
            | h -> ( match owner_of h with Ok o -> (o, []) | Error why -> (importer, [ ("owner", why) ]))
          in
          let size, size_problem =
            match String.lowercase_ascii (get "size") with
            | "" -> (Den.Burrow, [])
            | w -> (
              match Den.size_of_slug w with
              | Some s -> (s, [])
              | None -> (Den.Burrow, [ ("size", Printf.sprintf "“%s” isn't a size — a den is a burrow, a warren or a colony" (get "size")) ]))
          in
          let den : Den.t =
            { id = ""; name; region = Option.value (Region.canonical (get "region")) ~default:(get "region");
              size;
              tags = Den.tags_of_string (get "tags"); phone = get "phone"; owner = fst owner; owner_handle = snd owner;
              batch; created_at = at; updated_at = at }
          in
          let den_problems = violations Den.codec den ~column_of:(function f :: _ -> f | [] -> "name") ~cell_of:get in
          let fox, fox_problems =
            if get "contact" = "" && get "email" = "" then (None, [])
            else
              let fox : Fox.t =
                { id = ""; den = ""; name = get "contact"; email = String.lowercase_ascii (get "email"); title = get "title";
                  owner = ""; batch; created_at = at }
              in
              (Some fox, violations Fox.codec fox ~column_of:(function "name" :: _ -> "contact" | f :: _ -> f | [] -> "contact") ~cell_of:get)
          in
          let duplicate =
            if name = "" then []
            else if book name then [ ("name", Printf.sprintf "“%s” is already in the book" name) ]
            else
              match Hashtbl.find_opt seen (String.lowercase_ascii name) with
              | Some first -> [ ("name", Printf.sprintf "“%s” is in this file twice — line %d has it too" name first) ]
              | None -> []
          in
          match size_problem @ den_problems @ duplicate @ owner_problem @ fox_problems with
          | [] ->
            Hashtbl.replace seen (String.lowercase_ascii name) r.line;
            { line = r.line; name; outcome = Ready { den; fox } }
          | problems -> { line = r.line; name; outcome = Refused problems }
        end
      in
      let rows = List.map judge records in
      let count p = List.length (List.filter p rows) in
      Ok
        { rows; ignored;
          ready = count (fun r -> match r.outcome with Ready _ -> true | _ -> false);
          refused = count (fun r -> match r.outcome with Refused _ -> true | _ -> false);
          blank = count (fun r -> r.outcome = Blank) })

(* ── import: the workflows ───────────────────────────────────────────────────────────────────────── *)

let owner_of h =
  match Staffing.owner_by_handle h with
  | Some s -> Ok (s.id, s.handle)
  | None -> (
    match List.find_opt (fun (s : Staff.t) -> String.lowercase_ascii s.handle = String.lowercase_ascii h) (Staff.where []) with
    | Some s -> Error (Printf.sprintf "%s is a %s and can't own dens" s.handle (String.lowercase_ascii (Staff.role_label s.role)))
    | None -> Error (Printf.sprintf "Nobody here is called “%s”" h))

let judge ~uid ~(batch : Import_batch.t) =
  let names = List.map (fun (d : Den.t) -> String.lowercase_ascii d.name) (Den.where []) in
  preview ~book:(fun n -> List.mem (String.lowercase_ascii (String.trim n)) names) ~owner_of
    ~importer:(uid, Access.handle_of uid) ~batch:batch.id ~at:(Pulse.Schedule.now ()) batch.csv

let max_bytes = 2 * 1024 * 1024

(* step 1: keep the uploaded file as a draft batch — the preview page reads it back *)
let[@workflow] stage_import (uid : string) (filename : string) (csv : string) : Import_batch.t =
  Access.require uid Access.manage;
  if String.length csv > max_bytes then Fennec.invalid ~field:"sheet" "That file is over 2 MB — split it and import the parts";
  if String.trim csv = "" then Fennec.invalid ~field:"sheet" "That file is empty";
  Import_batch.create
    { id = ""; by = uid; by_handle = Access.handle_of uid; filename; csv; status = Draft; dens = 0; foxes = 0;
      at = Pulse.Schedule.now (); settled_at = 0. }

let batch ~uid id =
  Access.require uid Access.manage;
  match Import_batch.find_one Import_batch.([%q id = id]) with Some b -> b | None -> Fennec.not_found ()

(* step 2: confirm — every ready row lands, in one transaction, stamped with the batch *)
let[@workflow] apply_import (uid : string) (id : string) : Import_batch.t * Den.t list =
  let b = batch ~uid id in
  if b.status <> Draft then Fennec.invalid ~field:"action" "This import was already confirmed";
  match judge ~uid ~batch:b with
  | Error why -> Fennec.invalid ~field:"action" why
  | Ok p ->
    let landed =
      List.filter_map
        (fun r ->
          match r.outcome with
          | Ready { den; fox } ->
            let d = Den.create den in
            Option.iter (fun (f : Fox.t) -> ignore (Fox.create { f with den = d.id; owner = d.owner })) fox;
            Some (d, fox <> None)
          | Blank | Refused _ -> None)
        p.rows
    in
    let dens = List.map fst landed in
    let b =
      Import_batch.save
        { b with status = Applied; dens = List.length dens; foxes = List.length (List.filter snd landed);
          settled_at = Pulse.Schedule.now () }
    in
    (b, dens)

(* step 3 (if it was a mistake): take the batch back out — its dens, and everything on them *)
let[@workflow] undo_import (uid : string) (id : string) : Import_batch.t =
  let b = batch ~uid id in
  if b.status <> Applied then Fennec.invalid ~field:"action" "Only a confirmed import can be undone";
  let dens = Den.where Den.([%q batch = id]) in
  List.iter
    (fun (d : Den.t) ->
      let den = d.id in
      ignore (Pulse.remove Fox.collection ~where:Fox.([%q den = den]));
      ignore (Pulse.remove Deal.collection ~where:Deal.([%q den = den]));
      ignore (Pulse.remove Entry.collection ~where:Entry.([%q den = den]));
      ignore (Den.delete d))
    dens;
  Import_batch.save { b with status = Undone; settled_at = Pulse.Schedule.now () }

(* ── the format's own proofs ─────────────────────────────────────────────────────────────────────── *)

let judged ?(book = []) csv =
  preview
    ~book:(fun n -> List.exists (Den.same_name n) book)
    ~owner_of:(function "rumi" -> Ok ("u-rumi", "rumi") | "ash" -> Error "ash is a viewer and can't own dens" | h -> Error ("Nobody here is called “" ^ h ^ "”"))
    ~importer:("u-mara", "mara") ~batch:"b1" ~at:0. csv

let%test "every failure class gets its verdict, naming the column" =
  match
    judged ~book:[ "Den of Thorns" ]
      "name,region,size,owner,tags,phone,contact,email,title\n\
       Lantern Hollow,red canyon,warren,rumi,lamps; oil,,Iska,iska@hollow.example,Buyer\n\
       Glassworks,Mars,,,,,,,\n\
       Den of Thorns,North Rim,,,,,,,\n\
       ,,,,,,,,\n\
       Salt Cellar,Salt Flats,,,,,Vash,vash-at-cellar,\n\
       Ridge Camp,Dune Sea,,ash,,,,,\n\
       Lantern Hollow,Oasis Belt,,,,,,,\n\
       Cave Nine,Dune Sea,palace,,,,,,\n"
  with
  | Error _ -> false
  | Ok p ->
    let at line = List.find (fun r -> r.line = line) p.rows in
    let refused line column = match (at line).outcome with Refused ps -> List.mem_assoc column ps | _ -> false in
    p.ready = 1 && p.blank = 1 && p.refused = 6
    && (match (at 2).outcome with Ready { den; fox = Some f } -> den.region = "Red Canyon" && den.owner = "u-rumi" && den.tags = [ "lamps"; "oil" ] && f.email = "iska@hollow.example" | _ -> false)
    && refused 3 "region" && refused 4 "name" && (at 5).outcome = Blank && refused 6 "email" && refused 7 "owner"
    && refused 8 "name" && refused 9 "size"

let%test "a missing required column is the whole file's problem, said once" =
  match judged "den,area\nx,y\n" with Error why -> Fennec_hunt_unit.contains why "“name” or “region”" | Ok _ -> false

let%test "an unclosed quote names its line" =
  match judged "name,region\n\"Open,North Rim\n" with Error why -> Fennec_hunt_unit.contains why "Line 2" | Ok _ -> false

let%test "columns the importer doesn't know are reported, not silently dropped" =
  match judged "name,region,fax\nA,North Rim,123\n" with Ok p -> p.ignored = [ "fax" ] && p.ready = 1 | Error _ -> false

let%test "what export writes, the importer reads back to the same dens" =
  let den name region tags : Den.t =
    { id = name; name; region; size = Colony; tags; phone = "+1 555"; owner = "u-rumi"; owner_handle = "rumi"; batch = "";
      created_at = 0.; updated_at = 0. }
  in
  let dens = [ den "Den, of \"Quotes\"" "North Rim" [ "a"; "b" ]; den "=Formula Den" "Dune Sea" [] ] in
  let foxes_of = function "Den, of \"Quotes\"" -> [ { Fox.id = "f"; den = ""; name = "Iska"; email = "iska@q.example"; title = "Buyer"; owner = ""; batch = ""; created_at = 0. } ] | _ -> [] in
  match judged (export ~foxes_of dens) with
  | Ok p ->
    List.map (fun r -> match r.outcome with Ready { den; fox } -> Some (den.name, den.region, den.tags, den.owner, Option.map (fun (f : Fox.t) -> f.email) fox) | _ -> None) p.rows
    = [ Some ("Den, of \"Quotes\"", "North Rim", [ "a"; "b" ], "u-rumi", Some "iska@q.example");
        (* guarded on the way out (a spreadsheet never runs it), the same name on the way back in *)
        Some ("=Formula Den", "Dune Sea", [], "u-rumi", None) ]
  | Error _ -> false
