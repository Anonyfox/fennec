open Ppxlib

(* ---- the setup and the markup ---- *)

let rec is_unit p =
  match p.ppat_desc with Ppat_construct ({ txt = Lident "()"; _ }, None) -> true | Ppat_constraint (p, _) -> is_unit p | _ -> false

let is_unit_param p = match p.pparam_desc with Pparam_val (_, _, p) -> is_unit p | Pparam_newtype _ -> false

(* what a component's body ends in *)
let rec last e =
  match e.pexp_desc with
  | Pexp_let (_, _, body) | Pexp_open (_, body) | Pexp_letmodule (_, _, body) | Pexp_sequence (_, body) | Pexp_constraint (body, _) -> last body
  | _ -> e

(* [let n = !count in <p>{n}</p>] shows the number of the start for good. It is a warning, and {!Fur.peek} says that this is meant. *)
let warn_of_a_snapshot vb =
  match vb.pvb_expr with
  | [%expr Fur.get [%e? _]] | [%expr get [%e? _]] ->
    let name = Option.value (Tree.bound vb.pvb_pat) ~default:"this binding" in
    let text =
      Printf.sprintf
        "Fur: setup binding %S reads a signal once (at mount) — it is NOT reactive. For a value that updates, read the signal in the markup \
         ((get s) / !s) or use a memo."
        name
    in
    { vb with pvb_attributes = Tree.warning ~loc:vb.pvb_expr.pexp_loc "ocaml.ppwarning" text :: vb.pvb_attributes }
  | _ -> vb

(* Everything up to the markup is setup and stays where it is; the markup becomes the function that is called at each change. *)
let split ~props body =
  let rec go visible ~typed e =
    let desc =
      match e.pexp_desc with
      | Pexp_let (recursive, vbs, body) ->
        let after, vbs = Live_props.in_bindings ~props ~visible recursive vbs in
        Pexp_let (recursive, List.map warn_of_a_snapshot vbs, go after ~typed body)
      | Pexp_open (o, body) -> Pexp_open (o, go visible ~typed body)
      | Pexp_letmodule (name, m, body) -> Pexp_letmodule (name, m, go visible ~typed body)
      | Pexp_sequence (first, body) -> Pexp_sequence (Live_props.in_functions ~props ~visible first, go visible ~typed body)
      (* the type of the markup, and not of the function *)
      | Pexp_constraint (body, t) -> (go visible ~typed:(fun e -> typed { e with pexp_desc = Pexp_constraint (e, t) }) body).pexp_desc
      | _ ->
        let loc = e.pexp_loc in
        let markup = match e with [%expr fun () -> [%e? markup]] -> markup | _ -> typed e in
        [%expr fun () -> [%e Live_props.read_again ~props ~visible markup]].pexp_desc
    in
    { e with pexp_desc = desc }
  in
  go props ~typed:Fun.id body

(* [make … () () = …] has one [()] too many. OCaml reads it as [make … () = fun () -> …]; the place tells them apart, since
   "= fun" does not fit into three characters. Without that one the component is what its author means. *)
let without_a_surplus_unit params =
  match List.rev params with
  | b :: (a :: _ as rest) when is_unit_param a && is_unit_param b && b.pparam_loc.loc_start.pos_cnum - a.pparam_loc.loc_end.pos_cnum < 4 ->
    List.rev rest
  | _ -> params

(* A component ends its parameters with [()], and one without is something else, as the [make ctx] of a document's shell. An
   author may write the function around the markup out, [fun () -> …], and OCaml adds its [()] to the parameters if there is no
   setup before it. *)
let of_make make =
  match make.pexp_desc with
  | Pexp_function (params, typed, Pfunction_body body) -> (
    let component params body =
      let props = Live_props.of_params params in
      let typed, body =
        match (typed, last body) with
        | Some (Pconstraint t), { pexp_desc = Pexp_function _; _ } -> (Some (Pconstraint t), body)
        | Some (Pconstraint t), _ -> (None, { body with pexp_desc = Pexp_constraint (body, t) })
        | typed, _ -> (typed, body)
      in
      let body = split ~props body in
      { make with pexp_desc = Pexp_function (params, typed, Pfunction_body (if props = [] then body else Live_props.feed ~props body)) }
    in
    let has_props = List.exists (fun p -> not (is_unit_param p)) params in
    let params = without_a_surplus_unit params in
    match (List.rev params, last body) with
    | thunk :: (unit :: _ as rest), _ when is_unit_param thunk && is_unit_param unit ->
      let loc = body.pexp_loc in
      if has_props then component (List.rev rest) [%expr fun () -> [%e body]] else make
    | unit :: _, [%expr fun () -> [%e? _]] when is_unit_param unit -> if has_props then component params body else make
    | unit :: _, { pexp_desc = Pexp_function _; _ } when is_unit_param unit -> make
    | unit :: _, _ when is_unit_param unit -> component params body
    | _ -> make)
  | _ -> make

(* ---- a file that is a component ----
   With a [make] it is written out. Without one there is a [view], and the [let]s above it are its setup: they become the body
   of a [make] in its place, so that tests below can name it. All else stays as it is. *)

let rec shape str =
  let nested item =
    match item.pstr_desc with
    | Pstr_module ({ pmb_expr = { pmod_desc = Pmod_structure inner; _ } as m; _ } as mb) ->
      { item with pstr_desc = Pstr_module { mb with pmb_expr = { m with pmod_desc = Pmod_structure (shape inner) } } }
    | _ -> item
  in
  let str = List.map nested str in
  if List.exists (Tree.defines "make") str then
    Tree.map_bindings (fun vb -> if Tree.binds "make" vb then { vb with pvb_expr = of_make vb.pvb_expr } else vb) str
  else
    let of_view setup view =
      let loc = view.pexp_loc in
      let around body (recursive, vbs) = Ast_builder.Default.pexp_let ~loc recursive (List.map warn_of_a_snapshot vbs) body in
      [%stri let make () = [%e List.fold_left around [%expr fun () -> [%e view]] setup]]
    in
    let rec go setup others = function
      | [] -> None
      | ({ pstr_desc = Pstr_value (recursive, vbs); _ } : structure_item) :: rest -> (
        match List.find_opt (Tree.binds "view") vbs with
        | Some view -> Some (List.rev_append others (of_view setup view.pvb_expr :: rest))
        | None -> go ((recursive, vbs) :: setup) others rest)
      | item :: rest -> go setup (item :: others) rest
    in
    Option.value (go [] [] str) ~default:str

(* ---- <template> ---- *)

let of_template item =
  match item.pstr_desc with
  | Pstr_eval (({ pexp_desc = Pexp_apply ({ pexp_desc = Pexp_ident { txt = Lident "template"; _ }; _ }, args); _ } as e), _) when Tree.is_jsx e ->
    let loc = e.pexp_loc in
    let children = List.find_map (function (Labelled "children" | Optional "children"), c -> Some c | _ -> None) args in
    let view =
      match (children, Option.bind children Tree.elements) with
      | None, _ -> [%expr Fur.frag []]
      | _, Some [ one ] -> one
      | Some several, _ -> [%expr Fur.frag [%e several]]
    in
    [%stri let view = [%e view]]
  | _ -> item

let templates = List.map of_template

(* ---- the parameters of a route ----
   products/id_.mlx is given [let id = Fur.param_or "id" ""], and docs/rest__.mlx all that is left as [rest]. *)

let params_of file =
  let of_name name =
    let but n = String.sub name 0 (String.length name - n) in
    if String.length name >= 3 && String.ends_with ~suffix:"__" name then Some (but 2, "*")
    else if String.length name >= 2 && String.ends_with ~suffix:"_" name && not (String.ends_with ~suffix:"__" name) then Some (but 1, but 1)
    else None
  in
  List.filter_map of_name (String.split_on_char '/' (Filename.remove_extension file))

let with_params str =
  if List.exists (Tree.defines "make") str || not (List.exists (Tree.defines "view") str) then str
  else
    let param (name, key) =
      let loc = Location.none in
      let open Ast_builder.Default in
      let vb = value_binding ~loc ~pat:(pvar ~loc name) ~expr:[%expr Fur.param_or [%e estring ~loc key] ""] in
      pstr_value ~loc Nonrecursive [ { vb with pvb_attributes = [ Tree.warning ~loc "warning" "-26-27" ] } ]
    in
    List.map param (params_of (Tree.file str)) @ str
