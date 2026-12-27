open Burrow_sift

type field = { path : string; may_miss : bool; kind : string; rules : string list }
type t = (string * field list) list

(* a rule is one line *)
let on_a_line text = String.concat "\\n" (String.split_on_char '\n' text)

let rules_of = function
  | Sift.H_none -> [ "check" ]
  | H_min_len n -> [ Printf.sprintf "min_len %d" n ]
  | H_max_len n -> [ Printf.sprintf "max_len %d" n ]
  | H_pattern pattern -> [ "pattern " ^ on_a_line pattern ]
  | H_enum values -> List.map (fun value -> "one_of " ^ on_a_line value) values
  | H_min n -> [ Printf.sprintf "min %.17g" n ]
  | H_max n -> [ Printf.sprintf "max %.17g" n ]
  | H_multiple_of n -> [ Printf.sprintf "multiple_of %.17g" n ]
  | H_min_items n -> [ Printf.sprintf "min_items %d" n ]
  | H_max_items n -> [ Printf.sprintf "max_items %d" n ]
  | H_unique_items -> [ "unique_items" ]

let rec fields ?(may_miss = false) ?(rules = []) path view =
  let one ?(rules = rules) kind inside = { path; may_miss; kind; rules = List.sort_uniq compare rules } :: inside in
  let within prefix members = List.concat_map (fun (name, has_to_be, view) -> fields ~may_miss:(not has_to_be) (prefix ^ name) view) members in
  match (view : Sift.view) with
  | V_check (hint, view) -> fields ~may_miss ~rules:(rules_of hint @ rules) path view
  | V_option view -> fields ~may_miss:true ~rules path view
  | V_string -> one "text" []
  | V_int -> one "int" []
  | V_float -> one "float" []
  | V_bool -> one "bool" []
  | V_date -> one "date" []
  | V_id -> one "id" []
  | V_bson -> one "anything" []
  | V_unit -> one "null" []
  | V_list item -> one "list" (fields (path ^ "[]") item)
  | V_map item -> one "map" (fields (path ^ "{}") item)
  | V_obj members -> one "record" (within (path ^ ".") members)
  | V_variant (tag, cases) ->
    let case (name, members) =
      let path = Printf.sprintf "%s<%s>" path name in
      { path; may_miss = true; kind = "record"; rules = [] } :: within (path ^ ".") members
    in
    one ("record by " ^ tag) ~rules:(rules_of (H_enum (List.map fst cases)) @ rules) (List.concat_map case cases)

(* a document has no name of its own, so its fields begin with theirs *)
let of_document view =
  let bare path = if String.starts_with ~prefix:"." path then String.sub path 1 (String.length path - 1) else path in
  match fields "" view with
  | { kind = "record"; rules = []; _ } :: inside -> List.map (fun field -> { field with path = bare field.path }) inside
  | all -> List.map (fun field -> { field with path = bare field.path }) all

let declared () = List.sort_uniq compare (List.map (fun (Collection.Declared c) -> (Collection.name c, of_document (Sift.view (Collection.codec c)))) (Collection.declared ()))

let to_text t =
  let field f = Printf.sprintf "  %s%s: %s\n%s" f.path (if f.may_miss then "?" else "") f.kind (String.concat "" (List.map (Printf.sprintf "    %s\n") f.rules)) in
  String.concat "" (List.map (fun (name, fields) -> name ^ "\n" ^ String.concat "" (List.map field fields)) t)

let of_text text =
  let after n line = String.sub line n (String.length line - n) in
  let field line =
    (* no kind has a colon in it but one with a tag, and a path may *)
    let colon = Option.value (String.index_opt line ':') ~default:(String.length line) in
    let path = String.sub line 0 colon and kind = String.trim (after (min (String.length line) (colon + 1)) line) in
    let may_miss = String.ends_with ~suffix:"?" path in
    { path = (if may_miss then String.sub path 0 (String.length path - 1) else path); may_miss; kind; rules = [] }
  in
  let add t line =
    match t with
    | (name, f :: fields) :: others when String.starts_with ~prefix:"    " line -> (name, { f with rules = after 4 line :: f.rules } :: fields) :: others
    | (name, fields) :: others when String.starts_with ~prefix:"  " line -> (name, field (after 2 line) :: fields) :: others
    | t when String.trim line = "" -> t
    | t -> (line, []) :: t
  in
  List.fold_left add [] (String.split_on_char '\n' text)
  |> List.rev_map (fun (name, fields) -> (name, List.rev_map (fun f -> { f with rules = List.rev f.rules }) fields))

let%fixture order () =
  Sift.V_obj
    [ ("_id", true, V_id); ("note", false, V_option V_string); ("status", true, V_check (H_enum [ "paid"; "shipped" ], V_string));
      ("lines", true, V_check (H_min_items 1, V_list (V_obj [ ("slug", true, V_check (H_pattern "^a: b$", V_string)) ])));
      ("prices", true, V_map V_int); ("payment", true, V_variant ("kind", [ ("card", [ ("last4", true, V_string) ]); ("cash", []) ])) ]

let%fixture as_text () =
  {|orders
  _id: id
  note?: text
  status: text
    one_of paid
    one_of shipped
  lines: list
    min_items 1
  lines[]: record
  lines[].slug: text
    pattern ^a: b$
  prices: map
  prices{}: int
  payment: record by kind
    one_of card
    one_of cash
  payment<card>?: record
  payment<card>.last4: text
  payment<cash>?: record
|}

let%test "each field with what it holds, as it stands in the file" = Hunt_unit.check_eq "text" ~expected:(as_text ()) ~got:(to_text [ ("orders", of_document (order ())) ]); true

let%test "and it is read back" =
  let all = [ ("nothing", []); ("orders", of_document (order ())) ] in
  of_text (to_text all) = all && of_text "" = []
