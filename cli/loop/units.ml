type t = { name : string; needs : string list; shape : string; text : string }

let provides = "//# unitInfo: Provides: "
let requires = "//# unitInfo: Requires: "
let shape = "//# shape: "

(* the places where a line begins with this *)
let lines_with mark text =
  let length = String.length mark in
  let rec go from found =
    match String.index_from_opt text from '\n' with
    | Some at when at + 1 + length <= String.length text -> go (at + 1) (if text.[at + 1] = mark.[0] && String.equal (String.sub text (at + 1) length) mark then (at + 1) :: found else found)
    | _ -> List.rev found
  in
  go 0 (if String.starts_with ~prefix:mark text then [ 0 ] else [])

let first_line text = match String.index_opt text '\n' with Some at -> (String.sub text 0 at, String.sub text (at + 1) (String.length text - at - 1)) | None -> (text, "")
let after mark line = String.trim (String.sub line (String.length mark) (String.length line - String.length mark))
let name_of shape_line = let said = after shape shape_line in match String.index_opt said ':' with Some at -> String.sub said 0 at | None -> said

let read text =
  let starts = lines_with provides text in
  let rec cut = function
    | [] -> []
    | from :: rest ->
      let until = match rest with next :: _ -> next | [] -> String.length text in
      let name, body = first_line (String.sub text from (until - from)) in
      let needs, body = match first_line body with line, body when String.starts_with ~prefix:requires line -> (String.split_on_char ',' (after requires line) |> List.map String.trim, body) | _ -> ([], body) in
      let body = String.trim body in
      { name = after provides name; needs; shape = (match fst (first_line body) with line when String.starts_with ~prefix:shape line -> line | _ -> ""); text = body } :: cut rest
  in
  ((match starts with [] -> text | first :: _ -> String.sub text 0 first), cut starts)

let archive (before, units) =
  let one unit = String.concat "" [ provides; unit.name; "\n"; (if unit.needs = [] then "" else requires ^ String.concat ", " unit.needs ^ "\n"); unit.text; "\n\n" ] in
  before ^ String.concat "" (List.map one units)

let shapes units = String.concat "\n" (List.filter (( <> ) "") (List.map (fun unit -> unit.shape) units)) ^ "\n"

(* [Between] is the runtime, and the lines that say which file something was in *)
type piece = Between of string | Module of { name : string; mutable text : string }
type page = { pieces : piece array; places : (string, int) Hashtbl.t }

let of_pieces pieces =
  let places = Hashtbl.create 512 in
  Array.iteri (fun at -> function Module { name; _ } -> Hashtbl.replace places name at | Between _ -> ()) pieces;
  { pieces; places }

(* a module begins with its shape, and ends where the next line of this kind is *)
let page text =
  let marks = lines_with "//# " text in
  let rec cut from = function
    | [] -> [ String.sub text from (String.length text - from) ]
    | next :: rest -> String.sub text from (next - from) :: cut next rest
  in
  let piece text =
    if not (String.starts_with ~prefix:shape text) then [ Between text ]
    else
      let body = String.trim text in
      [ Module { name = name_of (fst (first_line body)); text = body }; Between (String.sub text (String.length body) (String.length text - String.length body)) ]
  in
  of_pieces (Array.of_list (List.concat_map piece (cut 0 marks)))

let script page = String.concat "" (Array.to_list (Array.map (function Between text | Module { text; _ } -> text) page.pieces))
let names page = List.filter_map (function Module { name; _ } -> Some name | Between _ -> None) (Array.to_list page.pieces)
let find page name = match Option.map (Array.get page.pieces) (Hashtbl.find_opt page.places name) with Some (Module { text; _ }) -> Some text | _ -> None

let put page (unit : t) =
  match Hashtbl.find_opt page.places unit.name with
  | None -> false
  | Some at ->
    let runs_before need = match Hashtbl.find_opt page.places need with Some its -> its < at | None -> false in
    List.for_all runs_before unit.needs && match page.pieces.(at) with Module piece -> piece.text <- unit.text; true | Between _ -> false

(* js_of_ocaml links the modules of a library that somebody before them, or a script, needs, in the order of the library and all in one place. So those of the app are chosen anew, and everything else stays: what no package
   has given to the page yet is not here. *)
let link_again page ~libraries ~is_gone ~entry =
  let own = Hashtbl.create 512 and wanted = Hashtbl.create 512 in
  List.iter (List.iter (fun (unit : t) -> Hashtbl.replace own unit.name unit)) libraries;
  let rec is_complete name =
    Hashtbl.mem wanted name
    ||
    match Hashtbl.find_opt own name with
    | None -> Hashtbl.mem page.places name && not (is_gone name)
    | Some unit -> Hashtbl.replace wanted name (); unit.shape <> "" && List.for_all is_complete unit.needs
  in
  let is_own = function Module { name; _ } -> Hashtbl.mem own name || is_gone name | Between _ -> false in
  let count = Array.length page.pieces in
  (* the line before a module that says which file it was in, and what is left behind it *)
  let belongs_to_own at = match page.pieces.(at) with
    | Module { name; _ } -> is_gone name
    | Between text -> if String.starts_with ~prefix:"//# " text then at + 1 < count && is_own page.pieces.(at + 1) else at > 0 && is_own page.pieces.(at - 1)
  in
  let library_of = Hashtbl.create 512 in
  List.iteri (fun number units -> List.iter (fun (unit : t) -> Hashtbl.replace library_of unit.name number) units) libraries;
  let placed = Hashtbl.create 4 in
  let modules units = List.concat_map (fun (unit : t) -> if Hashtbl.mem wanted unit.name then [ Module { name = unit.name; text = unit.text }; Between "\n\n" ] else []) units in
  let one at piece =
    match piece with
    | Module { name; _ } when Hashtbl.mem own name ->
      let number = Hashtbl.find library_of name in
      if Hashtbl.mem placed number then [] else (Hashtbl.replace placed number (); modules (List.nth libraries number))
    | Module { name; _ } when name = entry.name -> [ Module { name; text = entry.text } ]
    | piece -> if belongs_to_own at then [] else [ piece ]
  in
  if not (Hashtbl.mem page.places entry.name && List.for_all is_complete entry.needs) then None
  else
    let pieces = Array.of_list (List.concat (List.mapi one (Array.to_list page.pieces))) in
    let is_placed number units = Hashtbl.mem placed number || not (List.exists (fun (unit : t) -> Hashtbl.mem wanted unit.name) units) in
    if List.for_all Fun.id (List.mapi is_placed libraries) then Some (of_pieces pieces) else None

let%fixture library = "// Generated by js_of_ocaml\n//# buildInfo:kind=cma\n\n//# unitInfo: Provides: A\n//# shape: A:[F(1)]\n(a\n1);\n\n//# unitInfo: Provides: B\n//# unitInfo: Requires: A, Fur\n//# shape: B:[]\n(b);\n\n"
let%fixture linked = "// Generated by js_of_ocaml\n//# buildInfo:kind=unknown\n//# 7 \"runtime.js\"\nrun();\n//# 4 \"fur.cma.js\"\n//# shape: Fur:[N]\n(fur);\n\n//# 6 \"app.cma.js\"\n//# shape: A:[F(1)]\n(a\n1);\n\n//# 12 \"app.cma.js\"\n//# shape: B:[]\n(b);\n"

let%test "a library is its modules, and they are it" =
  let before, units = read library in
  units = [ { name = "A"; needs = []; shape = "//# shape: A:[F(1)]"; text = "//# shape: A:[F(1)]\n(a\n1);" }; { name = "B"; needs = [ "A"; "Fur" ]; shape = "//# shape: B:[]"; text = "//# shape: B:[]\n(b);" } ]
  && archive (before, units) = library && shapes units = "//# shape: A:[F(1)]\n//# shape: B:[]\n"

let%test "a module of a page is changed in its place, unless it needs what is not there before it" =
  let page = page linked in
  let b = { name = "B"; needs = [ "A"; "Fur" ]; shape = ""; text = "//# shape: B:[N]\n(new);" } in
  let as_it_was = script page = linked && names page = [ "Fur"; "A"; "B" ] && find page "A" = Some "//# shape: A:[F(1)]\n(a\n1);" in
  let refused = List.exists (put page) [ { b with needs = [ "Stdlib" ] }; { b with name = "C" }; { b with name = "A"; needs = [ "B" ] } ] in
  as_it_was && (not refused) && script page = linked && put page b && script page = String.concat "(new);\n" [ String.sub linked 0 (String.length linked - 21) ^ "//# shape: B:[N]\n"; "" ]

let%test "a page is linked again with the modules that it needs now" =
  let unit ?(needs = []) name = { name; needs; shape = "//# shape: " ^ name ^ ":[]"; text = Printf.sprintf "//# shape: %s:[]\n(%s);" name (String.lowercase_ascii name) } in
  let text units = String.concat "" ("run();\n" :: List.map (fun (file, name) -> Printf.sprintf "//# 4 \"%s\"\n%s\n\n" file (unit name).text) units) in
  let before = page (text [ ("fur", "Fur"); ("app", "Card"); ("app", "Old"); ("app", "Gone"); ("live", "Live"); ("pages", "Index"); ("entry", "Entry"); ("exit", "Exit") ]) in
  let app = [ unit "Money"; unit "Card" ~needs:[ "Fur"; "Money" ]; unit "Old"; unit "Unused" ] and pages = [ unit "Index" ~needs:[ "Card" ]; unit "New" ~needs:[ "Card"; "Live" ] ] in
  let linked needs = link_again before ~libraries:[ app; pages ] ~is_gone:(( = ) "Gone") ~entry:(unit "Entry" ~needs) in
  Option.map names (linked [ "Index"; "New" ]) = Some [ "Fur"; "Money"; "Card"; "Live"; "Index"; "New"; "Entry"; "Exit" ]
  && linked [ "Index"; "Unix" ] = None
