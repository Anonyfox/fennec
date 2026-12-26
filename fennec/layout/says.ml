(* what follows [let name] in the line, if it is that name and no longer one *)
let after name line =
  let start = "let " ^ name in
  let n = String.length start in
  if not (String.starts_with ~prefix:start line) then None
  else
    match if String.length line = n then ' ' else line.[n] with
    | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '\'' -> None
    | _ -> Some (String.sub line n (String.length line - n))

let is_t line =
  String.starts_with ~prefix:"type t" line
  && (String.length line = 6 || match line.[6] with 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '\'' -> false | _ -> true)

let defines_t source = List.exists is_t (String.split_on_char '\n' source)

let lines source name = List.filter_map (after name) (String.split_on_char '\n' source)
let has source ~name = lines source name <> []

let text source ~name =
  List.find_map (fun rest -> try Scanf.sscanf rest " = %S" Option.some with Scanf.Scan_failure _ | Failure _ | End_of_file -> None) (lines source name)

let%test "only what begins a line is said, and only under the whole name" =
  has "type t = int\nlet load () = ()" ~name:"load"
  && has "let load\n  conn = ()" ~name:"load"
  && not (List.exists (has ~name:"load") [ "let loaded = 1"; "  let load = 1 in"; "(* let load *)"; "let reload = 1" ])

let%test "a type t is one at the beginning of a line" =
  defines_t "let a = 1\ntype t = int" && defines_t "type t" && not (List.exists defines_t [ "type team = int"; "  type t = int"; "type t' = int"; "" ])

let%test "a text is said as it is written" =
  text "let base = \"/p\" (* here *)\n" ~name:"base" = Some "/p" && text "let base = prefix" ~name:"base" = None && text "" ~name:"base" = None
