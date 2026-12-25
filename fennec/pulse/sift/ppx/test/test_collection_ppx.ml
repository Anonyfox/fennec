(* GOLDEN: the derived form behaves byte-for-byte like the hand-written builder form — the ppx is
   only the pen. Conventions proven: id → "_id" (ObjectId-aware), trailing underscore stripped for
   the wire key (done_ → "done"), list tolerates absence, [@key]/[@check] deviations honored. *)

module B = Bson

(* the DERIVED side — the official surface *)
type t = {
  id : string;
  title : string; [@check fun s -> String.length s >= 3]
  done_ : bool;
  tags : string list;
  note : string; [@key "remark"]
}
[@@deriving collection ~name:"gtasks"]

(* the HAND-WRITTEN twin (what MODEL.md documents as the expansion) *)
let twin =
  Sift.(
    seal
      (record (fun id title done_ tags note -> { id; title; done_; tags; note })
      |> field doc_id (fun x -> x.id)
      |> field (req "title" (check (fun s -> String.length s >= 3) string)) (fun x -> x.title)
      |> field (req "done" bool) (fun x -> x.done_)
      |> field (opt_list "tags" string) (fun x -> x.tags)
      |> field (req "remark" string) (fun x -> x.note)))

let sample = { id = "a1"; title = "Hello"; done_ = true; tags = [ "x" ]; note = "n" }

let%test "golden: derived enc/dec ≡ hand-written (round-trip + identical wire bytes)" =
  let d1 = Sift.to_bson codec sample and d2 = Sift.to_bson twin sample in
  B.equal d1 d2
  && (match Sift.decode codec d2 with Ok v -> v = sample | Error _ -> false)
  && (match Sift.decode twin d1 with Ok v -> v = sample | Error _ -> false)

let%test "golden: conventions — done_ keys as \"done\"; [@key] honored; id is _id; absent list = []" =
  (match Sift.to_bson codec sample with
  | B.Document kvs ->
      List.mem_assoc "done" kvs && List.mem_assoc "remark" kvs && List.mem_assoc "_id" kvs
      && not (List.mem_assoc "done_" kvs) && not (List.mem_assoc "note" kvs)
  | _ -> false)
  &&
  match Sift.decode codec (B.doc [ ("_id", B.str "z"); ("title", B.str "abc"); ("done", B.Bool false); ("remark", B.str "r") ]) with
  | Ok v -> v.tags = []
  | Error _ -> false

let%test "golden: [@check] enforces (same battery as the server); view reflection identical" =
  (match Sift.decode codec (B.doc [ ("_id", B.str "z"); ("title", B.str "ab"); ("done", B.Bool false); ("remark", B.str "r") ]) with
  | Error _ -> true
  | Ok _ -> false)
  && Sift.view codec = Sift.view twin
  && Def.name collection = "gtasks"
  && B.equal (Def.validator collection) (Json_schema.validator twin)

(* ── projections: [%fields …] — Meteor's { fields: {…} } made a type-safe object ── *)
let%test "projection: [%fields] yields the wire doc AND an object of exactly those fields" =
  let card = [%fields title; done_] in
  (* the Mongo projection document — Meteor's { title: 1, done: 1 } *)
  (match Projection.project_doc card with
  | B.Document [ ("_id", B.Int 0); ("title", B.Int 1); ("done", B.Int 1) ] -> true (* _id auto-trimmed *)
  | _ -> false)
  &&
  (* decode a full stored doc into the PROJECTED object — only title/done survive, typed *)
  let stored = B.doc [ ("_id", B.str "z"); ("title", B.str "Hello"); ("done", B.Bool true); ("remark", B.str "x"); ("tags", B.array []) ] in
  match Projection.decode card stored with
  | Ok o -> o#title = "Hello" && o#done_ = true (* o#remark would be a COMPILE error: no method *)
  | Error _ -> false

let%test "projection: id is shipped only when explicitly projected (else _id:0 trims the wire)" =
  (match Projection.project_doc [%fields id; title] with
  | B.Document [ ("_id", B.Int 1); ("title", B.Int 1) ] -> true (* asked for id → no _id:0, _id:1 *)
  | _ -> false)
  &&
  let o = match Projection.decode [%fields id; title] (B.doc [ ("_id", B.str "k"); ("title", B.str "Title") ]) with Ok o -> o | Error _ -> assert false in
  o#id = "k" && o#title = "Title"

let%test "projection: $slice on an array field — wire carries {$slice}, the list type is unchanged" =
  (match Projection.project_doc [%fields title; slice tags 3] with
  | B.Document [ ("_id", B.Int 0); ("title", B.Int 1); ("tags", B.Document [ ("$slice", B.Int 3) ]) ] -> true
  | _ -> false)
  && (match Projection.project_doc [%fields slice tags 2 5] with
     | B.Document [ ("_id", B.Int 0); ("tags", B.Document [ ("$slice", B.Array [ B.Int 2; B.Int 5 ]) ]) ] -> true
     | _ -> false)
  &&
  (* the object still decodes tags as a string list (the slice trimmed the array, not the type) *)
  let o = match Projection.decode [%fields slice tags 2] (B.doc [ ("tags", B.array [ B.str "a"; B.str "b" ]) ]) with
    | Ok o -> o | Error _ -> assert false in
  o#tags = [ "a"; "b" ]

let%test "projection: of a list only the element that was matched, as a list still" =
  let found = [%fields title; matched tags] in
  B.equal (Projection.project_doc found) (B.doc [ ("_id", B.Int 0); ("title", B.Int 1); ("tags.$", B.Int 1) ])
  && match Projection.decode found (B.doc [ ("title", B.str "Hello"); ("tags", B.array [ B.str "b" ]) ]) with Ok o -> o#tags = [ "b" ] | Error _ -> false

let%test "projection: a missing projected field surfaces as a decode error (skip-policy fodder)" =
  let card = [%fields title; done_] in
  match Projection.decode card (B.doc [ ("title", B.str "only") ]) with Error _ -> true | Ok _ -> false

(* ── embedded records + dotted-path projections (nested object) ── *)
module Author = struct
  type t = { name : string; email : string } [@@deriving collection ~name:"_authors"]
end

module Post = struct
  type t = { id : string; title : string; author : Author.t }
  [@@deriving collection ~name:"posts"]
end

let%test "embedded record: the deriver nests the codec; the doc round-trips through Author.codec" =
  let p = { Post.id = "p1"; title = "Hi"; author = { Author.name = "Ada"; email = "a@x.io" } } in
  match Sift.decode Post.codec (Sift.to_bson Post.codec p) with
  | Ok q -> q = p && (match Sift.to_bson Post.codec p with
                      | B.Document kvs -> (match List.assoc_opt "author" kvs with Some (B.Document _) -> true | _ -> false)
                      | _ -> false)
  | Error _ -> false

let%test "dotted projection: author/name yields wire author.name AND a nested object" =
  let proj = Post.([%fields title; author / name]) in
  (match Projection.project_doc proj with
  | B.Document [ ("_id", B.Int 0); ("title", B.Int 1); ("author.name", B.Int 1) ] -> true
  | _ -> false)
  &&
  (* decode a full stored post → the projected nested object; o#author#name typed, o#author#email a COMPILE error *)
  let stored = B.doc [ ("_id", B.str "p1"); ("title", B.str "Hi");
                       ("author", B.doc [ ("name", B.str "Ada"); ("email", B.str "a@x.io") ]) ] in
  match Projection.decode proj stored with
  | Ok o -> o#title = "Hi" && o#author#name = "Ada"
  | Error _ -> false

let%test "dotted projection: siblings under one head merge into one nested object" =
  let proj = Post.([%fields author / name; author / email]) in
  (match Projection.project_doc proj with
  | B.Document [ ("_id", B.Int 0); ("author.name", B.Int 1); ("author.email", B.Int 1) ] -> true
  | _ -> false)
  &&
  let stored = B.doc [ ("author", B.doc [ ("name", B.str "Ada"); ("email", B.str "a@x.io") ]) ] in
  match Projection.decode proj stored with Ok o -> o#author#name = "Ada" && o#author#email = "a@x.io" | Error _ -> false

(* ── typed dotted-path SELECTORS (Sift.dot) — symmetric to dotted projections ── *)
let%test "Filter.eq over Sift.dot: nested selector compiles to the dotted wire key, value type checked" =
  let sel = Filter.eq (Sift.dot Post.Fields.author Author.Fields.name) "Ada" in
  (* Filter.eq Post.Fields.title 5 would be a TYPE error; dot's leaf (name:string) enforces the value *)
  match Filter.to_bson sel with
  | B.Document [ ("author.name", B.String "Ada") ] -> true
  | _ -> false

let%test "Sift.dot chains for deeper paths and keeps the leaf type" =
  let f = Sift.dot Post.Fields.author Author.Fields.email in
  Sift.field_name f = "author.email"
  && (match Filter.to_bson (Filter.in_ f [ "a@x.io"; "b@x.io" ]) with
     | B.Document [ ("author.email", B.Document [ ("$in", B.Array _) ]) ] -> true
     | _ -> false)

(* ── the friendly surface: validation attributes + [%q]/[%sort]/[%set] DSLs ── *)
module Friendly = struct
  type t = {
    id : string;
    title : string;   [@trim] [@non_empty] [@max_len 20]
    status : string;  [@one_of [ "todo"; "doing"; "done" ]]
    priority : int;   [@min 1] [@max 5]
    email : string;   [@lowercase] [@email]
  }
  [@@deriving collection ~name:"friendly"]
end

let%test "validation attributes: the inline catalog enforces (one model form, no builder)" =
  let open Friendly in
  let bad = B.doc [ ("_id", B.str "z"); ("title", B.str ""); ("status", B.str "nope");
                    ("priority", B.int 9); ("email", B.str "X@Y") ] in
  (match Sift.decode codec bad with
   | Error es -> List.length es >= 3   (* empty title + bad status + priority>5, all collected *)
   | Ok _ -> false)
  && (* trim + lowercase normalizers run *)
  (match Sift.decode codec (B.doc [ ("_id", B.str "z"); ("title", B.str "  Hi  "); ("status", B.str "todo");
                                     ("priority", B.int 2); ("email", B.str "ADA@X.IO") ]) with
   | Ok v -> v.title = "Hi" && v.email = "ada@x.io"
   | Error _ -> false)

let%test "[%q] / [%sort] / [%set]: expressions expand to the typed Filter/Sort/M (same wire as explicit)" =
  let open Friendly in
  let q = [%q status = "doing" && priority >= 2] in
  (* expands to a singleton clause list combining via Filter.all *)
  (match q with [ _ ] -> true | _ -> false)
  && Filter.to_bson (Filter.all q) = Filter.to_bson (Filter.all Filter.[ eq Fields.status "doing"; gte Fields.priority 2 ])
  && Sort.to_bson [%sort priority desc, title asc]
     = Sort.to_bson Sort.(by [ desc Fields.priority; asc Fields.title ])
  && Update.to_bson [%set status = "done"] = Update.to_bson Update.(all [ set Fields.status "done" ])

module Tagged = struct
  type t = { id : string; title : string; status : string; tags : string list } [@@deriving collection ~name:"tagged"]
end

let%test "[%q] a variable may share its field's name: the left side is the field, the right the value" =
  let status = "doing" and tags = "urgent" in
  Filter.to_bson (Filter.all Tagged.([%q status = status && has tags tags]))
  = Filter.to_bson (Filter.all Filter.[ eq Tagged.Fields.status "doing"; has Tagged.Fields.tags "urgent" ])

let%test "[%q] membership, array contains, regex and not read as OCaml and match the explicit form" =
  let open Tagged in
  let same q explicit = Filter.to_bson (Filter.all q) = Filter.to_bson (Filter.all explicit) in
  let ids = [ "a"; "b" ] in
  same [%q List.mem id ids] Filter.[ in_ Fields.id ids ]
  && same [%q has tags "urgent" && not (status = "done")] Filter.[ all [ has Fields.tags "urgent"; not_ (eq Fields.status "done") ] ]
  && same [%q title =~ "^Den" || List.mem status [ "todo"; "doing" ]]
       Filter.[ any [ regex Fields.title "^Den"; in_ Fields.status [ "todo"; "doing" ] ] ]

(* ── [%index] DSL — Meteor's Tasks.createIndex, typed, no Def/Index/asc/Fields tokens ── *)
module Indexed = struct
  type t = { id : string; email : string; team : string; rank : int } [@@deriving collection ~name:"indexed"]
  let () = [%index unique email; team; desc rank; unique (team, email)]
end

module Indexed_inside = struct
  type t = { id : string; owner : Author.t; editor : Author.t option; readers : Author.t list } [@@deriving collection ~name:"indexed_inside"]
  let () = [%index owner.name; unique owner.email; unique editor.email; unique (readers.email, desc id)]
end

let%test "[%index]: a field of an embedded record, and a unique one speaks of those that there are" =
  List.map (fun i -> (Index.name i, Index.partial i)) (Def.all_indexes Indexed_inside.collection)
  = [ ("fx_m_owner.name_1", None); ("fx_u_owner.email_1", None);
      ("fx_up_editor.email_1", Some (B.doc [ ("editor.email", B.doc [ ("$gte", B.str "") ]) ]));
      ("fx_up_readers.email_1___id_-1", Some (B.doc [ ("readers.email", B.doc [ ("$gte", B.str "") ]) ])) ]

(* [columns (…)]: what sums and groups ask for, side by side *)
module Indexed_columns = struct
  type t = { id : string; source : string; ms : int; owner : Author.t } [@@deriving collection ~name:"indexed_columns"]
  let () = [%index columns (source, ms, owner.name); columns ms; source]
end

let%test "[%index]: columns, in whatever order they are named" =
  let field name = (name, B.int 1) in
  List.map (fun i -> (Index.name i, Index.keys_bson i, Index.options i)) (Def.all_indexes Indexed_columns.collection)
  = [ ("fx_c_ms__owner.name__source", B.doc [ ("$**", B.str "columnstore") ], [ ("wildcardProjection", B.doc [ field "ms"; field "owner.name"; field "source" ]) ]);
      ("fx_c_ms", B.doc [ ("$**", B.str "columnstore") ], [ ("wildcardProjection", B.doc [ field "ms" ]) ]);
      ("fx_m_source_1", B.doc [ field "source" ], []) ]
  && not (List.exists Index.is_unique (Def.all_indexes Indexed_columns.collection))

let%test "[%index]: declares the right indexes (unique/asc/desc/compound) on the collection" =
  let names = List.sort compare (List.map Index.name (Def.all_indexes Indexed.collection)) in
  names = List.sort compare
    [ Index.(name (unique (asc Indexed.Fields.email)));
      Index.(name (asc Indexed.Fields.team));
      Index.(name (desc Indexed.Fields.rank));
      Index.(name (unique (compound [ asc Indexed.Fields.team; asc Indexed.Fields.email ]))) ]

(* [@@deriving model] — the DB-agnostic sibling: just Fields + codec, no name, no Mongo tail
   (a form/API model needs only fennec.pulse.sift, not a collection). *)
module Signup = struct
  type t = { email : string; age : int } [@@deriving model]
end

let%test "deriving model: generates Fields + a working codec (no collection name needed)" =
  Sift.field_name Signup.Fields.email = "email"
  && Sift.field_name Signup.Fields.age = "age"
  && (match Sift.decode Signup.codec (B.doc [ ("email", B.str "a@b"); ("age", B.int 5) ]) with
     | Ok v -> v.Signup.email = "a@b" && v.Signup.age = 5
     | Error _ -> false)

let () = exit (Hunt_unit.run ())
