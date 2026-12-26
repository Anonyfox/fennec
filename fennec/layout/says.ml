(* behind the attributes of a [let], as in [let[@limit 5, 0.1] submit] *)
let rec behind_attributes line at =
  let n = String.length line in
  let rec closing at depth = if at >= n then n else match line.[at] with '[' -> closing (at + 1) (depth + 1) | ']' when depth = 1 -> at + 1 | ']' -> closing (at + 1) (depth - 1) | _ -> closing (at + 1) depth in
  if at >= n then n
  else if line.[at] = ' ' then behind_attributes line (at + 1)
  else if line.[at] = '[' && at + 1 < n && line.[at + 1] = '@' then behind_attributes line (closing at 0)
  else at

(* what follows [let name] in the line, if it is that name and no longer one *)
let after name line =
  if not (String.starts_with ~prefix:"let " line || String.starts_with ~prefix:"let[@" line) then None
  else
    let line = let at = behind_attributes line 3 in String.sub line at (String.length line - at) in
    let n = String.length name in
    if not (String.starts_with ~prefix:name line) then None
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

let%test "what stands at a let does not hide its name" =
  List.for_all (has ~name:"submit") [ "let[@limit 5, 0.1] submit user t ="; "let[@limit a.[0], 1.] [@max_body 9] submit"; "let [@max_body 9] submit = 1" ]
  && not (List.exists (has ~name:"submit") [ "let[@limit 5, 0.1"; "let[@limit submit] load ="; "letter submit" ])

let%test "a type t is one at the beginning of a line" =
  defines_t "let a = 1\ntype t = int" && defines_t "type t" && not (List.exists defines_t [ "type team = int"; "  type t = int"; "type t' = int"; "" ])

let%test "a text is said as it is written" =
  text "let base = \"/p\" (* here *)\n" ~name:"base" = Some "/p" && text "let base = prefix" ~name:"base" = None && text "" ~name:"base" = None
