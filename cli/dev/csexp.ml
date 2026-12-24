(* See csexp.mli. *)

type t = Atom of string | List of t list

let rec write b = function
  | Atom a -> Printf.bprintf b "%d:%s" (String.length a) a
  | List items -> Buffer.add_char b '('; List.iter (write b) items; Buffer.add_char b ')'

let to_string v = let b = Buffer.create 256 in write b v; Buffer.contents b

exception Cut_off

let is_digit c = c >= '0' && c <= '9'

(* the value at [pos], and where it ends *)
let rec value s pos =
  if pos >= String.length s then raise Cut_off
  else if s.[pos] = '(' then items s (pos + 1) []
  else begin
    let digits = ref pos in
    while !digits < String.length s && is_digit s.[!digits] do incr digits done;
    if !digits = String.length s then raise Cut_off;
    if !digits = pos || s.[!digits] <> ':' then failwith "csexp: neither a list nor an atom";
    let from = !digits + 1 in
    match int_of_string_opt (String.sub s pos (!digits - pos)) with
    | None -> failwith "csexp: an atom of impossible length"
    | Some length when length > String.length s - from -> raise Cut_off
    | Some length -> (Atom (String.sub s from length), from + length)
  end

and items s pos before =
  if pos >= String.length s then raise Cut_off
  else if s.[pos] = ')' then (List (List.rev before), pos + 1)
  else let item, pos = value s pos in items s pos (item :: before)

let parse s = match value s 0 with v, _ -> v | exception Cut_off -> failwith "csexp: cut off"

let take s =
  match value s 0 with
  | v, stop -> Some (v, String.sub s stop (String.length s - stop))
  | exception Cut_off -> None

let field name = function
  | List fields -> List.find_map (function List [ Atom n; v ] when n = name -> Some v | _ -> None) fields
  | Atom _ -> None

let atom name record = match field name record with Some (Atom a) -> a | _ -> ""

let atoms name record =
  match field name record with Some (List items) -> List.filter_map (function Atom a -> Some a | List _ -> None) items | _ -> []

let records kind = function
  | List items -> List.filter_map (function List [ Atom k; record ] when k = kind -> Some record | _ -> None) items
  | Atom _ -> []

let%test "a record's fields, as an atom and as a list of them" =
  let record = List [ List [ Atom "name"; Atom "hare" ]; List [ Atom "needs"; List [ Atom "carrots"; Atom "clover" ] ] ] in
  records "animal" (List [ List [ Atom "plant"; List [] ]; List [ Atom "animal"; record ] ]) = [ record ]
  && atom "name" record = "hare" && atoms "needs" record = [ "carrots"; "clover" ] && atom "needs" record = "" && atoms "fears" record = []

let%test "a value is read as it was written" =
  let v = List [ Atom "id"; List []; List [ Atom ""; Atom "a:(b)" ] ] in
  to_string v = "(2:id()(0:5:a:(b)))" && parse (to_string v) = v

let%test "from a socket: nothing before the last byte, then the value and what follows it" =
  let whole = "(2:id10:0123456789)" in
  List.for_all (fun n -> take (String.sub whole 0 n) = None) (List.init (String.length whole) Fun.id)
  && take (whole ^ "(2:id") = Some (List [ Atom "id"; Atom "0123456789" ], "(2:id")

let%test "what is no canonical S-expression is refused" =
  let refused s = match parse s with _ -> false | exception Failure _ -> true in
  List.for_all refused [ ""; "id"; "(2:id"; "9:short"; ")"; "0x2:id"; "-1:"; "99999999999999999999:x" ]
