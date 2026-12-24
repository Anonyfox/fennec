(* Typed selectors over field handles — functions, not a parser: each combinator compiles to the
   same Bson selector the engine already executes, with field names and value encodings coming from
   the declaration (a renamed field is a compile error, not a silently-empty query). [raw] keeps
   the full Mongo operator surface reachable. *)

type t = (string * Bson.t) list

(* one operator: [{ field: { $op: value } }] *)
let op f op_ value : t = [ (Sift.field_name f, Bson.doc [ (op_, value) ]) ]

(* A document without a field is read as if it had [None] there, an empty list, or what its codec says. So it is found by that,
   too, and the database finds it by null. *)
let absent f = Option.map (Sift.field_enc f) (Sift.field_absent f)

let values f vs =
  let values = List.map (Sift.field_enc f) vs in
  match absent f with
  | Some value when List.exists (Bson.equal value) values && not (List.mem Bson.Null values) -> Bson.Null :: values
  | _ -> values

(* every document has an _id: the clause no document matches *)
let none : t = [ ("_id", Bson.Document [ ("$exists", Bson.Bool false) ]) ]

let all qs = List.concat qs
let any = function [] -> none | qs -> [ ("$or", Bson.Array (List.map (fun q -> Bson.Document q) qs)) ]
let not_ (q : t) = [ ("$nor", Bson.Array [ Bson.Document q ]) ] (* NOR of one clause = NOT *)

(* To a database each element of a list is a value of the field, too. So in a list of lists [[]] also finds each one with an empty
   list in it, and in a list of options null each one with a None. There it has to be asked how long the list is. *)
let has_odd_elements f =
  let rec bare = function Sift.V_check (_, view) -> bare view | view -> view in
  match bare (Sift.field_view f) with
  | V_list item | V_option (V_list item) -> (match bare item with V_list _ | V_option _ | V_bson -> true | _ -> false)
  | _ -> false

let empty_list = Bson.Array []
let is_odd_empty f v = has_odd_elements f && Bson.equal (Sift.field_enc f v) empty_list

let is_empty f =
  let of_none = op f "$size" (Bson.int 0) in
  if absent f = Some empty_list then any [ of_none; op f "$exists" (Bson.Bool false) ] else of_none

let in_ f vs =
  let empty, vs = List.partition (is_odd_empty f) vs in
  let others = op f "$in" (Bson.Array (values f vs)) in
  if empty = [] then others else any [ is_empty f; others ]

let nin f vs =
  let empty, vs = List.partition (is_odd_empty f) vs in
  let others = op f "$nin" (Bson.Array (values f vs)) in
  if empty = [] then others else all [ not_ (is_empty f); others ]

let eq f v : t =
  if is_odd_empty f v then is_empty f
  else match values f [ v ] with [ value ] -> [ (Sift.field_name f, value) ] | several -> op f "$in" (Bson.Array several)

let ne f v =
  if is_odd_empty f v then not_ (is_empty f)
  else match values f [ v ] with [ value ] -> op f "$ne" value | several -> op f "$nin" (Bson.Array several)

let compared op_ holds f v =
  let value = Sift.field_enc f v in
  let clause = op f op_ value in
  match absent f with
  | Some default when default <> Bson.Null && holds (Bson.compare default value) 0 -> any [ clause; [ (Sift.field_name f, Bson.Null) ] ]
  | _ -> clause

let lt f v = compared "$lt" ( < ) f v
let lte f v = compared "$lte" ( <= ) f v
let gt f v = compared "$gt" ( > ) f v
let gte f v = compared "$gte" ( >= ) f v
let exists f b = op f "$exists" (Bson.Bool b)

(* array membership *)
let has f v =
  let element = Sift.field_elem_enc f v in
  if has_odd_elements f then op f "$elemMatch" (Bson.doc [ ("$eq", element) ]) else [ (Sift.field_name f, element) ]

(* to the database, no list contains all of nothing *)
let contains_all f = function
  | [] -> all []
  | vs when has_odd_elements f -> all (List.map (has f) vs)
  | vs -> op f "$all" (Bson.Array (List.map (Sift.field_elem_enc f) vs))

let size f n = if n = 0 then eq f [] else op f "$size" (Bson.int n)
let regex ?(opts = "") f re =
  ignore (f : string Sift.field);
  let body = ("$regex", Bson.str re) :: (if opts = "" then [] else [ ("$options", Bson.str opts) ]) in
  [ (Sift.field_name f, Bson.doc body) ]

(* what somebody has typed is no pattern: each sign in it stands for itself *)
let contains f typed =
  let sign = function
    | ('\\' | '^' | '$' | '.' | '|' | '?' | '*' | '+' | '(' | ')' | '[' | ']' | '{' | '}') as c -> Printf.sprintf "\\%c" c
    | c -> String.make 1 c
  in
  if typed = "" then all []
  else if String.contains typed '\000' || not (String.is_valid_utf_8 typed) then none (* no text in a database has these *)
  else regex ~opts:"i" f (String.concat "" (List.map sign (List.of_seq (String.to_seq typed))))

(* nothing at all would match every document, which a [remove] would take away *)
let raw (b : Bson.t) : t = match b with Bson.Document kvs -> kvs | _ -> invalid_arg "Filter.raw takes a document, as {name: \"Den\"}"
let to_bson (q : t) : Bson.t = Bson.Document q
