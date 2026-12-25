(* Declarative indexes over field handles — declared once with the model, reconciled at boot. The
   NAME deterministically encodes the spec (fields+directions+unique) under the [fx_] prefix, so
   reconcile matches by name: a changed declaration yields a new name (old dropped, new created), and
   only [fx_]-named indexes are ever auto-dropped (never _id_ or a hand-made index). *)

type key = { field : string; direction : int; has_value : Bson.t option (* what a document fulfils that has a value there; none if each has *) }
type t = Keys of { keys : key list; unique : bool } | Columns of string list (* fields, sorted: their order says nothing *)

(* To a database all documents without a value have the same one there, null, and an empty list is a value, too. So a text or a number
   is asked for, and of the other types that there is anything. *)
let has_value f =
  let rec lowest = function
    | Sift.V_check (_, view) | V_option view | V_list view -> lowest view
    | V_string -> Some (Bson.str "")
    | V_int | V_float -> Some (Bson.Float neg_infinity)
    | _ -> None
  in
  if not (Sift.field_may_miss f) then None
  else Some (Bson.doc [ (match lowest (Sift.field_view f) with Some value -> ("$gte", value) | None -> ("$exists", Bson.Bool true)) ])

let keys = function Keys { keys; _ } -> keys | Columns _ -> invalid_arg "Index: an index of columns has no keys, so it is neither unique nor a part of one"

let one direction f = Keys { keys = [ { field = Sift.field_name f; direction; has_value = has_value f } ]; unique = false }
let asc f = one 1 f
let desc f = one (-1) f
let compound is = Keys { keys = List.concat_map keys is; unique = false }
let unique i = Keys { keys = keys i; unique = true }
let columns is = Columns (List.sort_uniq compare (List.map (fun k -> k.field) (List.concat_map keys is)))

let each value fields = Bson.Document (List.map (fun field -> (field, value)) fields)

let keys_bson = function
  | Keys { keys; _ } -> Bson.Document (List.map (fun k -> (k.field, Bson.int k.direction)) keys)
  | Columns _ -> each (Bson.str "columnstore") [ "$**" ]

let options = function Keys _ -> [] | Columns fields -> [ ("wildcardProjection", each (Bson.int 1) fields) ]
let is_unique = function Keys { unique; _ } -> unique | Columns _ -> false

let partial = function
  | Keys { keys; unique = true } -> (
    match List.filter_map (fun k -> Option.map (fun has -> (k.field, has)) k.has_value) keys with
    | [] -> None
    | clauses -> Some (Bson.Document clauses))
  | Keys _ | Columns _ -> None

(* the deterministic fennec name: fx_<u|up|m>_<field_dir__field_dir…>, or fx_c_<field__field…> — stable +
   spec-encoding, so reconcile is name-based and a spec change is a new name *)
let name i =
  let named kind parts = Printf.sprintf "fx_%s_%s" kind (String.concat "__" parts) in
  match i with
  | Columns fields -> named "c" fields
  | Keys { keys; unique } ->
    named (if partial i <> None then "up" else if unique then "u" else "m") (List.map (fun k -> Printf.sprintf "%s_%d" k.field k.direction) keys)

(* burrow and a MongoDB both say "… index: NAME dup key: …" *)
let taken_in indexes refusal =
  let words = String.split_on_char ' ' refusal in
  List.find_map (function Keys { keys; unique = true } as i when List.mem (name i) words -> Some (List.nth keys (List.length keys - 1)).field | _ -> None) indexes

let is_fennec_name s = String.length s >= 3 && String.sub s 0 3 = "fx_"

(* the declaration registry — like the publication/method registries: app-static, global. Keyed by
   collection NAME (no dependency on Def — Def already holds Index.t). Reconcile reads it at boot.
   Declarations add up: a model may say [%index] once for all of them or once for each. The same one
   again (the console evaluates a model anew) counts once. *)
let _registry : (string, t list) Hashtbl.t = Hashtbl.create 16
let for_collection collection = Option.value ~default:[] (Hashtbl.find_opt _registry collection)
let register collection (ixs : t list) =
  let known = for_collection collection in
  let add all ix = if List.mem ix all then all else all @ [ ix ] in
  Hashtbl.replace _registry collection (List.fold_left add known ixs)
