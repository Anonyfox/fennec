open Ppxlib

(* the props as one value: [title], or [(title, count)] *)
let tuple ~loc ~one ~many f names = match names with [ name ] -> one ~loc (f name) | names -> many ~loc (List.map f names)

let without names bound = List.filter (fun name -> not (List.mem name bound)) names
let bound_by vbs = List.concat_map (fun vb -> (Names.bound_by_pattern vb.pvb_pat).values) vbs

let of_params params =
  let bound p = match p.pparam_desc with Pparam_val (_, _, p) -> (Names.bound_by_pattern p).values | Pparam_newtype _ -> [] in
  List.fold_left (fun all name -> if List.mem name all then all else all @ [ name ]) [] (List.concat_map bound params)

(* [let (title, _) = Fur.get __fur_props in e], with those of the props that [e] names *)
let read_again ~props ~visible e =
  let open Ast_builder.Default in
  let loc = e.pexp_loc in
  let names = Names.of_code#expression e Names.nothing in
  let is_named name = List.mem name visible && Names.(of_value names name <> nobody) in
  if not (List.exists is_named props) then e
  else
    let pat = tuple ~loc ~one:(fun ~loc:_ p -> p) ~many:ppat_tuple (fun name -> if is_named name then pvar ~loc name else ppat_any ~loc) props in
    let vb = value_binding ~loc ~pat ~expr:[%expr Fur.get __fur_props] in
    pexp_let ~loc Nonrecursive [ { vb with pvb_attributes = [ Tree.warning ~loc "ocaml.warning" "-26-27" ] } ] e

(* Every function of the setup reads the props again when it is called; one inside of it has them from there. *)
let functions ~props =
  object (self)
    inherit [string list] Ast_traverse.map_with_context as super

    method! expression visible e =
      if visible = [] then e
      else
        let desc =
          match e.pexp_desc with
          | Pexp_function (params, constr, body) ->
            let visible = without visible (of_params params) in
            let in_case c = { c with pc_rhs = read_again ~props ~visible:(without visible (Names.bound_by_pattern c.pc_lhs).values) c.pc_rhs } in
            let body =
              match body with
              | Pfunction_body body -> Pfunction_body (read_again ~props ~visible body)
              | Pfunction_cases (cases, loc, attributes) -> Pfunction_cases (List.map in_case cases, loc, attributes)
            in
            Pexp_function (params, constr, body)
          | Pexp_let (recursive, vbs, body) ->
            let after, vbs = self#bindings visible recursive vbs in
            Pexp_let (recursive, vbs, self#expression after body)
          | Pexp_for (pat, first, last, direction, body) ->
            let inside = without visible (Names.bound_by_pattern pat).values in
            Pexp_for (pat, self#expression visible first, self#expression visible last, direction, self#expression inside body)
          | Pexp_letop _ -> e.pexp_desc
          | _ -> (super#expression visible e).pexp_desc
        in
        { e with pexp_desc = desc }

    method! case visible c = super#case (without visible (Names.bound_by_pattern c.pc_lhs).values) c

    (* what is still the prop's name after a [let], and the [let] *)
    method bindings visible recursive vbs =
      let after = without visible (bound_by vbs) in
      let inside = if recursive = Recursive then after else visible in
      (after, List.map (fun vb -> { vb with pvb_expr = self#expression inside vb.pvb_expr }) vbs)
  end

let in_functions ~props ~visible = (functions ~props)#expression visible
let in_bindings ~props ~visible = (functions ~props)#bindings visible

(* whether two of the props are the very same: [fun (a1, a2) (b1, b2) -> a1 == b1 && a2 == b2] *)
let same ~loc props =
  let open Ast_builder.Default in
  let side name = List.mapi (fun i _ -> Printf.sprintf "__fur_%s%d" name i) props in
  let pattern = tuple ~loc ~one:(fun ~loc:_ p -> p) ~many:ppat_tuple (pvar ~loc) in
  let equal a b = [%expr [%e evar ~loc a] == [%e evar ~loc b]] in
  let all = List.map2 equal (side "a") (side "b") in
  [%expr fun [%p pattern (side "a")] [%p pattern (side "b")] -> [%e List.fold_left (fun all one -> [%expr [%e all] && [%e one]]) (List.hd all) (List.tl all)]]

let feed ~props body =
  let loc = body.pexp_loc in
  let value = tuple ~loc ~one:(fun ~loc:_ e -> e) ~many:Ast_builder.Default.pexp_tuple (Ast_builder.Default.evar ~loc) props in
  [%expr Fur.props ~eq:[%e same ~loc props] [%e value] (fun __fur_props -> [%e body])]
