(* Typed sort keys over field handles — replaces the stringly [~sort:(Bson.doc [("title",1)])] with
   [Sort.[ asc Fields.title; desc Fields.created ]]: a renamed field is a compile error, order is
   the list order. Compiles to the Mongo sort document the engine already executes. *)

type t = (string * Bson.t) list

let asc f = [ (Sift.field_name f, Bson.int 1) ]
let desc f = [ (Sift.field_name f, Bson.int (-1)) ]
let by keys = List.concat keys
let raw (b : Bson.t) : t = match b with Bson.Document keys -> keys | _ -> invalid_arg "Sort.raw takes a document, as {score: -1}"
let to_bson (keys : t) : Bson.t = Bson.Document keys
