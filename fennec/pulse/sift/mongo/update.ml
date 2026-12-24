(* Typed modifiers over field handles — the $-operators with the strings taken out of app code.
   Modifiers GROUP by operator when combined ([all]), exactly the document Mongo expects. *)

(* an operator and what it assigns, and what the fields have against the new values *)
type t = { operators : (string * (string * Bson.t) list) list; errors : Sift.error list }

let nothing = { operators = []; errors = [] }
let one op f value = { nothing with operators = [ (op, [ (Sift.field_name f, value) ]) ] }
let checked verdict m = match verdict with Ok () -> m | Error errors -> { m with errors }
let unset f = one "$unset" f (Bson.str "")

(* A [None] and an empty list are stored by leaving the field out, so [set] takes it away, as a save does. A [None] is less than
   any value. *)
let assign op ?(left_out = fun _ -> nothing) f v =
  checked (Sift.field_validate f v) (if Sift.field_left_out f v then left_out f else one op f (Sift.field_enc f v))

let set f v = assign "$set" ~left_out:unset f v
let set_on_insert f v = assign "$setOnInsert" f v
let min f v = assign "$min" ~left_out:unset f v
let max f v = assign "$max" f v
let inc f (n : int) = one "$inc" f (Bson.int n)
let inc_f f (x : float) = one "$inc" f (Bson.Float x)
let mul f (n : int) = one "$mul" f (Bson.int n)
let mul_f f (x : float) = one "$mul" f (Bson.Float x)
let add op f v = checked (Sift.field_elem_validate f v) (one op f (Sift.field_elem_enc f v))
let push f v = add "$push" f v
let add_to_set f v = add "$addToSet" f v
let pull f v = one "$pull" f (Sift.field_elem_enc f v)
let pull_all f vs = one "$pullAll" f (Bson.Array (List.map (Sift.field_elem_enc f) vs))
let pop_first f = one "$pop" f (Bson.int (-1))
let pop_last f = one "$pop" f (Bson.int 1)
let rename f ~to_ = one "$rename" f (Bson.str (Sift.field_name to_))

let whole codec encoded =
  let others = List.filter (fun (name, _) -> name <> "_id") (Bson.fields encoded) in
  let gone = List.filter (( <> ) "_id") (Sift.left_out codec encoded) in
  { nothing with operators = ("$set", others) :: (if gone = [] then [] else [ ("$unset", List.map (fun name -> (name, Bson.str "")) gone) ]) }

let raw (b : Bson.t) =
  let refuse what = invalid_arg ("Update.raw takes operators with their fields, as {$set: {name: \"Den\"}}, which " ^ what ^ " is not") in
  match b with
  | Bson.Document operators ->
      let operator = function op, Bson.Document fields when String.starts_with ~prefix:"$" op -> (op, fields) | name, _ -> refuse name in
      { nothing with operators = List.map operator operators }
  | _ -> refuse "a pipeline"

let all ms =
  let add all (op, fields) =
    match List.assoc_opt op all with Some others -> (op, others @ fields) :: List.remove_assoc op all | None -> (op, fields) :: all
  in
  { operators = List.rev (List.fold_left add [] (List.concat_map (fun m -> m.operators) ms)); errors = List.concat_map (fun m -> m.errors) ms }

(* without any operator it would be taken for the whole new document, and everything that the old one had would be gone *)
let to_bson m =
  if m.errors <> [] then raise (Sift.Invalid m.errors);
  match (all [ m ]).operators with
  | [] -> Bson.doc [ ("$set", Bson.doc []) ]
  | operators -> Bson.Document (List.map (fun (op, fields) -> (op, Bson.Document fields)) operators)
