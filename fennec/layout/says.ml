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

type page = { loads : bool; submits : bool; crosses : bool; asks : bool; is_island : bool }

let page source =
  let lines = List.filter (fun line -> String.starts_with ~prefix:"let" line || String.starts_with ~prefix:"type t" line) (String.split_on_char '\n' source) in
  let has name = List.exists (fun line -> after name line <> None) lines in
  { loads = has "load"; submits = has "submit"; crosses = List.exists is_t lines; asks = has "access"; is_island = Fur_tools.Islands.is_one source }

let%test "what is asked of every page, at once" =
  page "type t = int\nlet load () = ()\n let submit = 1\nlet[@limit 5, 0.1] access = may read" = { loads = true; submits = false; crosses = true; asks = true; is_island = false }
  && page "let submit () t = t\nlet loads = 1\ntype tree = int" = { loads = false; submits = true; crosses = false; asks = false; is_island = false }

(* the labels of the parameters, and where the [=] behind them stands *)
let parameters text =
  let n = String.length text in
  let rec closing at depth = if at >= n then n else match text.[at] with '(' | '[' | '{' -> closing (at + 1) (depth + 1) | ')' | ']' | '}' -> if depth = 1 then at + 1 else closing (at + 1) (depth - 1) | _ -> closing (at + 1) depth in
  let rec word at = if at < n && (match text.[at] with 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '\'' -> true | _ -> false) then word (at + 1) else at in
  let rec go labels at =
    if at >= n then None
    else
      match text.[at] with
      | '=' -> Some (List.rev labels, at + 1)
      | '~' ->
        let from = if at + 1 < n && text.[at + 1] = '(' then at + 2 else at + 1 in
        let stop = word from in
        go (String.sub text from (stop - from) :: labels) (if from = at + 2 then closing (at + 1) 0 else stop)
      | '(' | '[' | '{' -> go labels (closing at 0)
      | _ -> go labels (at + 1)
  in
  go [] 0

let in_one_line text = String.concat " " (List.filter (( <> ) "") (String.split_on_char ' ' (String.map (function '\n' | '\t' | '\r' -> ' ' | c -> c) text)))

(* an item goes on for as long as its lines are indented *)
let rec items = function
  | [] -> []
  | line :: rest ->
    let rec inside taken = function line :: rest when line = "" || line.[0] = ' ' || line.[0] = '\t' -> inside (line :: taken) rest | rest -> (List.rev taken, rest) in
    let more, rest = inside [] rest in
    (line, more) :: items rest

let read rest more = Option.map (fun (labels, at) -> let text = String.concat "\n" (rest :: more) in (labels, in_one_line (String.sub text at (String.length text - at)))) (parameters (String.concat "\n" (rest :: more)))
let function_ source ~name = List.find_map (fun (line, more) -> Option.bind (after name line) (fun rest -> read rest more)) (items (String.split_on_char '\n' source))

let actions source =
  let prefix = "let%action" in
  let of_one (line, more) =
    if not (String.starts_with ~prefix line) then None
    else
      let n = String.length prefix in
      let line = let at = behind_attributes line n in String.sub line at (String.length line - at) in
      match String.index_opt line ' ' with
      | None -> None
      | Some stop -> Option.map (fun (labels, _) -> (String.sub line 0 stop, labels)) (read (String.sub line stop (String.length line - stop)) more)
  in
  List.filter_map of_one (items (String.split_on_char '\n' source))

let outline source =
  let of_item (line, more) =
    if String.starts_with ~prefix:"let%action" line || List.exists (fun name -> after name line <> None) [ "access"; "base"; "static" ] then Some (String.concat "\n" (line :: more))
    else if is_t line then Some "type t"
    else List.find_opt (fun name -> after name line <> None) [ "load"; "submit" ]
  in
  String.concat "\n" (List.filter_map of_item (items (String.split_on_char '\n' source)))

let%test "what a page does is not what the app is made of" =
  let page body access = "type t = int\nlet access = " ^ access ^ "\nlet load () =\n  " ^ body ^ "\nlet view _ = " ^ body in
  outline (page "1" "public") = outline (page "2" "public") && outline (page "1" "public") <> outline (page "1" "may read") && outline "let load = 1" <> outline "let submit = 1"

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

let%test "a function is read with its labels, over several lines" =
  let source = "let a = 1\nlet call ~(room : string)\n    ~at:(when_ : float) ?x (t : t) : unit =\n  Room.add\n\n    room\nlet b = 2" in
  function_ source ~name:"call" = Some ([ "room"; "at" ], "Room.add room") && function_ source ~name:"b" = Some ([], "2") && function_ source ~name:"c" = None

let%test "so are the actions of a page" =
  actions "let%action[@limit 5, 1. /. 60.] report ~slug () (reason : Report.reason) =\n  stay ()\nlet x = 1\nlet%action leave () = stay ()" = [ ("report", [ "slug" ]); ("leave", []) ]

let is_of_a_name = function 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '\'' -> true | _ -> false

(* behind a comment that begins here, or nowhere if none ends *)
let behind_a_comment text at =
  let n = String.length text in
  let rec go at depth =
    if at + 1 >= n then None
    else if text.[at] = '(' && text.[at + 1] = '*' then go (at + 2) (depth + 1)
    else if text.[at] = '*' && text.[at + 1] = ')' then if depth = 1 then Some (at + 2) else go (at + 2) (depth - 1)
    else go (at + 1) depth
  in
  go at 0

(* It is read letter by letter, since every save asks. A name counts where a module can stand: behind [<], in front of a dot and in a line about modules. *)
let names text =
  let n = String.length text and found = Hashtbl.create 16 in
  let line_says at =
    let from = match String.rindex_from_opt text at '\n' with Some i -> i + 1 | None -> 0 in
    let line = String.sub text from (at - from) in
    List.exists (fun word -> let k = String.length word in let rec is at = at + k <= String.length line && (String.sub line at k = word || is (at + 1)) in is 0) [ "module "; "open "; "open! "; "include " ]
  in
  let rec stop at = if at < n && is_of_a_name text.[at] then stop (at + 1) else at in
  let rec go at =
    if at < n then
      match text.[at] with
      | '(' when at + 1 < n && text.[at + 1] = '*' -> go (Option.value (behind_a_comment text at) ~default:(at + 2))
      | 'A' .. 'Z' ->
        let last = stop at in
        let is_opened = at > 0 && text.[at - 1] = '<' in
        let has_a_part = last + 1 < n && text.[last] = '.' && (match text.[last + 1] with 'a' .. 'z' | 'A' .. 'Z' | '_' | '(' | '[' | '{' -> true | _ -> false) in
        if is_opened || has_a_part || line_says at then Hashtbl.replace found (String.sub text at (last - at)) ();
        go last
      | c when is_of_a_name c -> go (stop at)
      | _ -> go (at + 1)
  in
  go 0;
  List.sort compare (List.of_seq (Hashtbl.to_seq_keys found))

let names_of_types text = names (String.concat "\n" (List.filter (fun item -> List.exists (fun word -> String.starts_with ~prefix:word item) [ "type "; "module "; "open "; "include " ]) (List.map (fun (line, more) -> String.concat "\n" (line :: more)) (items (String.split_on_char '\n' text)))))

let%test "the modules that a text names" =
  names "open Mark\nmodule C = Cards (* <Old /> (* Older.x *) *)\nlet a = <Card kind=Small>Total. <Row.island /></Card>\nlet b = Shop.Price.(of_ 1) + let open Sums in \"(*\" ^ \"it's\" ^ Money.zero"
  = [ "C"; "Card"; "Cards"; "Mark"; "Money"; "Price"; "Row"; "Shop"; "Sums" ]
  && names_of_types "type t = { kind : Kind.t;\n  size : Size.t }\nlet view = <Card />" = [ "Kind"; "Size" ]
