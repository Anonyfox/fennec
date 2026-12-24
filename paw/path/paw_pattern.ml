(* See paw_pattern.mli. *)

type step = Name of string (* as a plain path has it *) | One of string | Rest of string
type t = step list

(* Whether a name is a hole is seen in the pattern as it was written: %3A is a colon that only stands there. *)
let of_string pattern =
  let called name = String.sub name 1 (String.length name - 1) in
  let rec steps = function
    | [] -> []
    | [ "*" ] -> [ Rest "*" ]
    | [ name ] when name.[0] = '*' -> [ Rest (called name) ]
    | name :: after when name.[0] = ':' -> One (called name) :: steps after
    | name :: after -> List.map (fun name -> Name name) (Paw_path.split (Paw_path.plain name)) @ steps after
  in
  steps (Paw_path.split pattern)

let path pattern =
  let names = List.filter_map (function Name name -> Some name | One _ | Rest _ -> None) pattern in
  if List.compare_lengths names pattern = 0 then Some ("/" ^ String.concat "/" names) else None

let meant name = if String.contains name '%' then Paw_path.utf_8 (Paw_path.decode name) else name

let taken ~rest pattern names =
  let rec go values pattern names =
    match (pattern, names) with
    | [], [] -> Some (List.rev values)
    | [ Rest called ], names -> Some (List.rev ((called, String.concat "/" (List.map rest names)) :: values))
    | One called :: pattern, name :: names -> go ((called, meant name) :: values) pattern names
    | Name this :: pattern, name :: names when String.equal this name -> go values pattern names
    | _ -> None
  in
  go [] pattern names

let read = taken ~rest:(fun name -> if String.contains name '%' then String.concat "%2F" (String.split_on_char '/' (meant name)) else name)

let fill pattern values =
  let value called =
    match List.assoc_opt called values with
    | Some value -> value
    | None -> invalid_arg (Printf.sprintf "a link needs a value for %S" called)
  in
  Paw_path.of_names
    (List.concat_map (function Name name -> [ Paw_path.decode name ] | One called -> [ value called ] | Rest called -> String.split_on_char '/' (value called)) pattern)

let spread pattern path = Option.map (fill pattern) (taken ~rest:meant pattern (Paw_path.split path))
