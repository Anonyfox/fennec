(* Typed modifiers over field handles — the $-operators with the strings taken out of app code.
   Modifiers GROUP by operator when combined ([all]), exactly the document Mongo expects. *)

type t = (string * (string * Bson.t) list) list (* operator -> assignments *)

let one op kv = [ (op, [ kv ]) ]
let set f v = one "$set" (Sift.field_name f, Sift.field_enc f v)
let unset f = one "$unset" (Sift.field_name f, Bson.str "")
let inc f (n : int) = one "$inc" (Sift.field_name f, Bson.int n)
let inc_f f (x : float) = one "$inc" (Sift.field_name f, Bson.Float x)
let push f v = one "$push" (Sift.field_name f, Sift.field_elem_enc f v)
let add_to_set f v = one "$addToSet" (Sift.field_name f, Sift.field_elem_enc f v)
let pull f v = one "$pull" (Sift.field_name f, Sift.field_elem_enc f v)
let pull_all f vs = one "$pullAll" (Sift.field_name f, Bson.Array (List.map (Sift.field_elem_enc f) vs))
let pop_first f = one "$pop" (Sift.field_name f, Bson.int (-1))
let pop_last f = one "$pop" (Sift.field_name f, Bson.int 1)
let min f v = one "$min" (Sift.field_name f, Sift.field_enc f v)
let max f v = one "$max" (Sift.field_name f, Sift.field_enc f v)
let mul f (n : int) = one "$mul" (Sift.field_name f, Bson.int n)
let mul_f f (x : float) = one "$mul" (Sift.field_name f, Bson.Float x)
let set_on_insert f v = one "$setOnInsert" (Sift.field_name f, Sift.field_enc f v)
let rename f ~to_ = one "$rename" (Sift.field_name f, Bson.str (Sift.field_name to_))
let whole codec encoded : t =
  let others = List.filter (fun (name, _) -> name <> "_id") (Bson.fields encoded) in
  let gone = List.filter (( <> ) "_id") (Sift.left_out codec encoded) in
  ("$set", others) :: (if gone = [] then [] else [ ("$unset", List.map (fun name -> (name, Bson.str "")) gone) ])

let raw (b : Bson.t) : t =
  let refuse what = invalid_arg ("Update.raw takes operators with their fields, as {$set: {name: \"Den\"}}, which " ^ what ^ " is not") in
  match b with
  | Bson.Document operators ->
      List.map
        (function
          | op, Bson.Document fields when String.starts_with ~prefix:"$" op -> (op, fields)
          | name, _ -> refuse name)
        operators
  | _ -> refuse "a pipeline"

let all (ms : t list) : t =
  List.fold_left
    (fun acc m ->
      List.fold_left
        (fun acc (op, kvs) ->
          match List.assoc_opt op acc with
          | Some prev -> (op, prev @ kvs) :: List.remove_assoc op acc
          | None -> (op, kvs) :: acc)
        acc m)
    [] ms
  |> List.rev

(* without any operator it would be taken for the whole new document, and everything that the old one had would be gone *)
let to_bson (m : t) : Bson.t =
  match all [ m ] with
  | [] -> Bson.doc [ ("$set", Bson.doc []) ]
  | operators -> Bson.Document (List.map (fun (op, kvs) -> (op, Bson.Document kvs)) operators)
