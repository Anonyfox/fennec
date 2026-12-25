open Ppxlib

(* ---- What stands between braces: {expr} ---- *)

(* what makes a list *)
let makes_a_list name =
  List.mem name
    [ "each"; "Fur.each"; "List.map"; "List.mapi"; "List.rev_map"; "List.map2"; "List.filter_map"; "List.concat_map"; "List.concat";
      "List.flatten"; "List.init"; "List.rev"; "Array.to_list" ]

(* What makes markup, and so needs no {!Fur.node} around it. Of anything else [Fur.node] finds out itself. *)
let makes_markup name =
  let own = [ "node"; "frag"; "text"; "raw" ] in
  List.mem name own
  || List.mem name (List.map (( ^ ) "Fur.") (own @ [ "h"; "comp"; "with_key"; "csrf_field"; "outlet" ]))
  || String.starts_with ~prefix:"Fur_html." name
  || String.ends_with ~suffix:".make" name

(* A list, by the function that makes it, is one fragment, also when it is empty. Any other value goes through {!Fur.node},
   which makes a text of a number or a string. It goes by what the expression ends in, so each branch of a condition is a
   child of its own: one can be a text and the other an element, and an [if] without an [else] is nothing where its condition
   does not hold. *)
let rec child c =
  let loc = c.pexp_loc in
  match c.pexp_desc with
  | Pexp_ifthenelse (cond, yes, no) ->
    let no = match no with Some no -> child no | None -> [%expr Fur.frag []] in
    { c with pexp_desc = Pexp_ifthenelse (cond, child yes, Some no) }
  | Pexp_match (v, cases) -> { c with pexp_desc = Pexp_match (v, List.map (fun case -> { case with pc_rhs = child case.pc_rhs }) cases) }
  | Pexp_unreachable -> c
  | Pexp_let (recursive, vbs, body) -> { c with pexp_desc = Pexp_let (recursive, vbs, child body) }
  | Pexp_sequence (first, last) -> { c with pexp_desc = Pexp_sequence (first, child last) }
  | Pexp_open (o, body) -> { c with pexp_desc = Pexp_open (o, child body) }
  | Pexp_apply ({ pexp_desc = Pexp_ident { txt = Lident "|>"; _ }; _ }, [ _; (Nolabel, last) ])
    when Option.fold ~none:false ~some:makes_a_list (match Tree.ident last with None -> Tree.head last | name -> name) ->
    [%expr Fur.frag [%e c]]
  | _ -> (
    match (Tree.elements c, Tree.head c) with
    | Some items, _ -> [%expr Fur.frag [%e Ast_builder.Default.elist ~loc (List.map child items)]]
    | None, Some name when makes_a_list name -> [%expr Fur.frag [%e c]]
    | None, Some name when makes_markup name -> c
    | None, _ -> [%expr Fur.node [%e c]])

(* ---- Elements ----
   The attributes of an element are known when it is compiled, so it becomes [Fur.h tag [ … ] children] at once, each attribute
   written as its kind wants it and all in the order of the table: the vnode that [Fur_html] would build, without its function
   of fifty arguments and without a byte of it in a bundle. *)

let text_of = function Labelled name | Optional name -> name | Nolabel -> ""

(* how many letters are between two names *)
let distance a b =
  let la = String.length a and lb = String.length b in
  let d = Array.init (la + 1) (fun i -> Array.init (lb + 1) (fun j -> if i = 0 then j else if j = 0 then i else 0)) in
  for i = 1 to la do
    for j = 1 to lb do
      let c = if Char.lowercase_ascii a.[i - 1] = Char.lowercase_ascii b.[j - 1] then 0 else 1 in
      d.(i).(j) <- min (min (d.(i - 1).(j) + 1) (d.(i).(j - 1) + 1)) (d.(i - 1).(j - 1) + c)
    done
  done;
  d.(la).(lb)

(* strokeWidth → stroke_width *)
let snake name =
  let b = Buffer.create (String.length name + 4) in
  String.iter (function 'A' .. 'Z' as c -> Buffer.add_char b '_'; Buffer.add_char b (Char.lowercase_ascii c) | c -> Buffer.add_char b c) name;
  Buffer.contents b

(* The table's own name for an attribute. React's spelling is fine as well: onKeyDown and onDoubleClick for an event, strokeWidth
   for one with a dash, tabIndex for one without. *)
let canonical (accepted : Fur_html_spec.attr list) name =
  let accepts name = List.exists (fun (a : Fur_html_spec.attr) -> a.label = name) accepted in
  let lower = String.lowercase_ascii name in
  if accepts name || String.length name <= 2 then name
  else if String.starts_with ~prefix:"on" name then
    let lower = if lower = "ondoubleclick" then "ondblclick" else lower in
    let is_it (a : Fur_html_spec.attr) = a.kind = Event && String.lowercase_ascii a.label = lower in
    match List.find_opt is_it accepted with Some a -> a.label | None -> name
  else match List.find_opt accepts [ snake name; lower ] with Some own -> own | None -> name

let refuse_attribute ~loc tag name (spec : Fur_html_spec.element) accepted =
  let near (a : Fur_html_spec.attr) = match distance name a.label with d when d <= 2 -> Some (d, a.label) | _ -> None in
  let hint = match List.sort compare (List.filter_map near accepted) with (_, l) :: _ -> Printf.sprintf " Did you mean %s?" l | [] -> "" in
  let own = match spec.own with [] -> "none" | own -> String.concat ", " (List.map (fun (a : Fur_html_spec.attr) -> a.label) own) in
  Location.raise_errorf ~loc "<%s> has no attribute %s.%s Its own: %s (plus the global ones, the on* events, data_*/aria_* and attrs=)." tag name
    hint own

(* one attribute that was given, in front of the others *)
let with_attribute ~loc (a : Fur_html_spec.attr) label v others =
  let name = Ast_builder.Default.estring ~loc a.name in
  let written v =
    match a.kind with
    | Str -> [%expr Fur.attr [%e name] [%e v]]
    | Int -> [%expr Fur.attr [%e name] (string_of_int [%e v])]
    | Num -> [%expr Fur.attr [%e name] (Fur.num [%e v])]
    | Event -> [%expr Fur.on [%e name] [%e v]]
    | Bool -> [%expr Fur.attr [%e name] [%e name]]
    | Booleanish -> [%expr Fur.attr [%e name] (if [%e v] then "true" else "false")]
  in
  match (label, a.kind) with
  | Optional _, Bool -> [%expr match [%e v] with Some true -> [%e written v] :: [%e others] | _ -> [%e others]]
  | Optional _, _ -> [%expr match [%e v] with Some __fur_v -> [%e written [%expr __fur_v]] :: [%e others] | None -> [%e others]]
  | _, Bool -> (
    match v with
    | [%expr true] -> [%expr [%e written v] :: [%e others]]
    | [%expr false] -> others
    | _ -> [%expr if [%e v] then [%e written v] :: [%e others] else [%e others]])
  | _ -> [%expr [%e written v] :: [%e others]]

let element ~loc tag ~key ~labeled ~tail ~children =
  let open Ast_builder.Default in
  let spec =
    match Fur_html_spec.find tag with
    | Some spec -> spec
    | None ->
      Location.raise_errorf ~loc
        "<%s> is no element of HTML. For a component, use its module (<My_widget />); for a custom element, call Fur.h %S [ ... ] [ ... ] directly." tag tag
  in
  let accepted = Fur_html_spec.attrs spec in
  let given =
    List.map
      (fun (label, (v : expression)) ->
        let name = canonical accepted (text_of label) in
        if not (List.exists (fun (a : Fur_html_spec.attr) -> a.label = name) accepted) then refuse_attribute ~loc:v.pexp_loc tag name spec accepted;
        (name, (label, v)))
      labeled
  in
  let add (a : Fur_html_spec.attr) others =
    match List.assoc_opt a.label given with None -> others | Some (label, v) -> with_attribute ~loc a label v others
  in
  let attrs = List.fold_right add accepted tail and children = if spec.void then [%expr []] else children in
  match key with
  | Some key -> [%expr Fur.h ~key:[%e key] [%e estring ~loc spec.tag] [%e attrs] [%e children]]
  | None -> [%expr Fur.h [%e estring ~loc spec.tag] [%e attrs] [%e children]]

(* ---- Islands ----
   [<Oracle.island deck=(d) />] is [Fur.Island.render Oracle.island Oracle.{ deck = d }]: the attributes are the record of the
   props, so OCaml itself tells of a missing or unknown one. [props=(v)] gives props that are no record; none at all are [()]. *)
let island ~loc path args =
  let open Ast_builder.Default in
  let field (label, (arg : expression)) =
    match label with
    | Labelled "children" | Optional "children" -> (
      match arg with [%expr []] -> None | _ -> Location.raise_errorf ~loc:arg.pexp_loc "an island takes no children: pass what it shows as props")
    | Labelled name -> Some (name, arg)
    | Optional name ->
      Location.raise_errorf ~loc:arg.pexp_loc "island props are a record: ?%s cannot be optional here (make the field an option and pass it)" name
    | Nolabel -> None
  in
  let props =
    match List.filter_map field args with
    | [] -> [%expr ()]
    | [ ("props", v) ] -> v
    | fields when List.mem_assoc "props" fields ->
      Location.raise_errorf ~loc "props=(…) passes the whole props value; it cannot be combined with field attributes"
    | fields -> pexp_record ~loc (List.map (fun (name, v) -> ({ txt = Ldot (path, name); loc }, v)) fields) None
  in
  [%expr Fur.Island.render [%e pexp_ident ~loc { txt = Ldot (path, "island"); loc }] [%e props]]

(* ---- What the parser of [.mlx] makes of <…>, and what it becomes ---- *)

(* onClick=(count += 1) is a handler as onClick=(fun () -> …) and onClick=handler are *)
let handler v = match v.pexp_desc with Pexp_function _ | Pexp_ident _ -> v | _ -> let loc = v.pexp_loc in [%expr fun () -> [%e v]]
let is_event name = String.length name > 2 && String.starts_with ~prefix:"on" name && name.[2] >= 'A' && name.[2] <= 'Z'
let is_dashed name = String.starts_with ~prefix:"data_" name || String.starts_with ~prefix:"aria_" name
let dashes = String.map (function '_' -> '-' | c -> c)

(* the children, and whether none stand there *)
let children_of ~loc args =
  match List.find_map (function (Labelled "children" | Optional "children"), c -> Some c | _ -> None) args with
  | None -> ([%expr []], false)
  | Some written -> (
    match Tree.elements written with
    | Some items -> (Ast_builder.Default.elist ~loc (List.map child items), items = [])
    | None -> (written, false))

(* the key, as a text, and the other attributes *)
let key_of ~loc args =
  let is_key = function (Labelled "key" | Optional "key"), _ -> true | _ -> false in
  let is_other = function (Labelled "children" | Optional "children" | Nolabel), _ -> false | arg -> not (is_key arg) in
  (Option.map (fun (_, key) -> [%expr Fur.skey [%e key]]) (List.find_opt is_key args), List.filter is_other args)

let component ~loc path args =
  let open Ast_builder.Default in
  let children, none = children_of ~loc args and key, args = key_of ~loc args in
  let args = if none then args else args @ [ (Labelled "children", children) ] in
  let make = pexp_ident ~loc { txt = Ldot (path, "make"); loc } in
  let setup = [%expr fun () -> [%e pexp_apply ~loc make (args @ [ (Nolabel, [%expr ()]) ])]] in
  let cid = estring ~loc (String.concat "." (Longident.flatten_exn path)) in
  match key with
  | Some key -> [%expr Fur.comp ~cid:[%e cid] ~key:[%e key] [%e setup]]
  | None -> [%expr Fur.comp ~cid:[%e cid] [%e setup]]

(* An element's own attributes come first, then data-* and aria-*, the scope of its styles, and at last each list that [attrs=]
   brings: of two with the same name a browser takes the first. *)
let html ~loc ~scope tag args =
  let open Ast_builder.Default in
  let attr name v = [%expr Fur.attr [%e estring ~loc name] [%e v]] in
  let children, _ = children_of ~loc args and key, args = key_of ~loc args in
  let sort (labeled, extra, lists) = function
    | Labelled "attrs", list -> (labeled, extra, list :: lists)
    | Labelled name, v when is_dashed name -> (labeled, attr (dashes name) v :: extra, lists)
    | Labelled name, v when is_event name -> ((Labelled name, handler v) :: labeled, extra, lists)
    | arg -> (arg :: labeled, extra, lists)
  in
  let labeled, extra, lists = List.fold_left sort ([], [], []) args in
  let extra = match scope with Some scope -> attr "data-fur" (estring ~loc scope) :: extra | None -> extra in
  let tail = List.fold_right (fun list all -> [%expr [%e all] @ [%e list]]) lists (elist ~loc (List.rev extra)) in
  element ~loc tag ~key ~labeled:(List.rev labeled) ~tail ~children

let expand ~scope e =
  let loc = e.pexp_loc in
  match e.pexp_desc with
  | Pexp_apply ({ pexp_desc = Pexp_ident { txt; _ }; _ }, args) -> (
    match txt with
    | Ldot (path, "island") -> island ~loc path args
    | Ldot (path, "createElement") -> component ~loc path args
    (* what is read of <>…</> *)
    | Lident "__frag" -> [%expr Fur.frag [%e fst (children_of ~loc args)]]
    | Lident tag -> html ~loc ~scope tag args
    | _ -> e)
  | Pexp_apply _ -> e
  | _ -> [%expr ()]

(* ---- !s and s := v ----
   In a component they are {!Fur.get} and {!Fur.set}, so a signal is read and written as a ref is. A ref there is a type error
   and never a wrong read. *)
let signal e =
  let loc = e.pexp_loc in
  match e with
  | [%expr ![%e? signal]] -> [%expr Fur.get [%e signal]]
  | [%expr [%e? signal] := [%e? v]] -> [%expr Fur.set [%e signal] [%e v]]
  | _ -> e

let lower ~scope ~signals =
  let map =
    object
      inherit Ast_traverse.map as super

      method! expression e =
        let e = super#expression e in
        let e = if Tree.is_jsx e then expand ~scope e else e in
        if signals then signal e else e
    end
  in
  map#structure
