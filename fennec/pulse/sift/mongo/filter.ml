(* Typed selectors over field handles — functions, not a parser: each combinator compiles to the
   same Bson selector the engine already executes, with field names and value encodings coming from
   the declaration (a renamed field is a compile error, not a silently-empty query). [raw] keeps
   the full Mongo operator surface reachable. *)

type t = (string * Bson.t) list

(* one comparison operator: [{ field: { $op: value } }] *)
let op f op_ v = [ (Sift.field_name f, Bson.doc [ (op_, Sift.field_enc f v) ]) ] [@@inline]
let eq f v = [ (Sift.field_name f, Sift.field_enc f v) ]
let ne f v = op f "$ne" v
let lt f v = op f "$lt" v
let lte f v = op f "$lte" v
let gt f v = op f "$gt" v
let gte f v = op f "$gte" v
let in_ f vs = [ (Sift.field_name f, Bson.doc [ ("$in", Bson.Array (List.map (Sift.field_enc f) vs)) ]) ]
let nin f vs = [ (Sift.field_name f, Bson.doc [ ("$nin", Bson.Array (List.map (Sift.field_enc f) vs)) ]) ]
let exists f b = [ (Sift.field_name f, Bson.doc [ ("$exists", Bson.Bool b) ]) ]
let has f v = [ (Sift.field_name f, Sift.field_elem_enc f v) ] (* array membership *)
let contains_all f vs =
  [ (Sift.field_name f, Bson.doc [ ("$all", Bson.Array (List.map (Sift.field_elem_enc f) vs)) ]) ]
let size f n = [ (Sift.field_name f, Bson.doc [ ("$size", Bson.int n) ]) ]
let regex ?(opts = "") f re =
  ignore (f : string Sift.field);
  let body = ("$regex", Bson.str re) :: (if opts = "" then [] else [ ("$options", Bson.str opts) ]) in
  [ (Sift.field_name f, Bson.doc body) ]
let not_ (q : t) = [ ("$nor", Bson.Array [ Bson.Document q ]) ] (* NOR of one clause = NOT *)
let all qs = List.concat qs

(* every document has an _id: the clause no document matches *)
let none : t = [ ("_id", Bson.Document [ ("$exists", Bson.Bool false) ]) ]

let any = function [] -> none | qs -> [ ("$or", Bson.Array (List.map (fun q -> Bson.Document q) qs)) ]

(* nothing at all would match every document, which a [remove] would take away *)
let raw (b : Bson.t) : t = match b with Bson.Document kvs -> kvs | _ -> invalid_arg "Filter.raw takes a document, as {name: \"Den\"}"
let to_bson (q : t) : Bson.t = Bson.Document q
