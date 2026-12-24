open Ppxlib

let refuse loc format = Location.raise_errorf ~loc ("fennec: " ^^ format)

let has_a_part_for_the_server file =
  (object
     inherit [bool] Ast_traverse.fold as super
     method! expression e found = found || Names.is_servers e || super#expression e found
  end)
    #structure
    file false

(* Does the browser need the thing of this name? Under an [open] a name may be the opened module's. If the server's part uses
   one of that name too, nobody can tell whether it is a helper of both or a secret. *)
let is_browsers ~others name (users : Names.users) =
  match users with
  | { browser = Some { sure = false; place }; server = true } ->
      refuse place
        "the server's part of this file uses `%s`, and here, after an `open` or in `M.( … )`, it may be that one or the \
         module's own. What the browser's part uses goes to the browser, so say which: name it outside of the `open`, or \
         give one of the two another name"
        name
  | { browser = Some _; _ } -> true
  | { browser = None; server = true } -> false
  | { browser = None; server = false } -> others = `Stays

let names_of_bindings bindings = List.fold_right Names.of_code#value_binding bindings Names.nothing

(* The bindings that the browser needs, and the others. [names] are those of what follows; in a [let rec] what the staying
   ones name themselves counts too. *)
let parted ~others ~stays recursive bindings names =
  let is_needed names vb =
    match (Names.bound_by_pattern vb.pvb_pat).values with
    | [] -> others = `Stays
    | own -> List.exists (fun name -> stays name (Names.of_value names name)) own
  in
  let rec grown staying =
    let names = Names.together names (names_of_bindings staying) in
    let more = List.filter (is_needed names) bindings in
    if List.compare_lengths more staying = 0 then staying else grown more
  in
  let staying = List.filter (is_needed names) bindings in
  let staying = if recursive = Recursive then grown staying else staying in
  (staying, List.filter (fun vb -> not (List.memq vb staying)) bindings)

(* ---- a function that a parameter brings ---- *)

(* Its body stands at the caller's, and the browser has that. *)
let refuse_what_a_caller_brings =
  let rec first e =
    match e.pexp_desc with Pexp_ident { txt = Lident name; _ } -> Some name | Pexp_field (e, _) | Pexp_constraint (e, _) -> first e | _ -> None
  in
  let but bound params = List.filter (fun name -> not (List.mem name bound.Names.values)) params in
  object (self)
    inherit [string list * bool] Ast_traverse.map_with_context as super

    method! expression ((params, in_the_servers) as context) e =
      let refuse_if_brought e =
        match first e with
        | Some name when List.mem name params ->
            refuse e.pexp_loc
              "the server's part calls `%s`, which is a parameter: its body stands where this is called, and the browser gets \
               that. Write what the server does here"
              name
        | _ -> ()
      in
      match e.pexp_desc with
      | Pexp_extension (_, PStr [ { pstr_desc = Pstr_eval (servers, _); _ } ]) when Names.is_servers e ->
          refuse_if_brought servers;
          ignore (self#expression (params, true) servers);
          e
      | Pexp_apply ({ pexp_desc = Pexp_ident { txt = Ldot (_, "fn"); _ }; _ }, [ (Nolabel, fetch) ]) when in_the_servers ->
          refuse_if_brought fetch;
          super#expression context e
      | Pexp_apply (f, _) when in_the_servers ->
          refuse_if_brought f;
          super#expression context e
      | Pexp_function (own, _, _) ->
          let bound = List.concat_map (fun p -> match p.pparam_desc with Pparam_val (_, _, p) -> (Names.bound_by_pattern p).values | _ -> []) own in
          let params = List.filter (fun name -> not (List.mem name bound)) params in
          super#expression ((if in_the_servers then params else bound @ params), in_the_servers) e
      | Pexp_let (recursive, bindings, body) ->
          let after = (but (Names.bound_by_bindings bindings) params, in_the_servers) in
          let of_binding vb = { vb with pvb_expr = self#expression (if recursive = Recursive then after else context) vb.pvb_expr } in
          { e with pexp_desc = Pexp_let (recursive, List.map of_binding bindings, self#expression after body) }
      | _ -> super#expression context e

    method! case (params, in_the_servers) c = super#case (but (Names.bound_by_pattern c.pc_lhs) params, in_the_servers) c
  end

(* ---- the [let]s inside of the browser's code ---- *)

(* A component may bind something for its fetcher alone: that is the server's too. The mark that replaces it keeps what it
   names, for whoever looks at the code around it. *)
let mark_inner_lets =
  let marked e = Ast_builder.Default.(value_binding ~loc:e.pexp_loc ~pat:(ppat_any ~loc:e.pexp_loc) ~expr:(Names.servers e)) in
  object
    inherit Ast_traverse.map as super

    method! expression e =
      let e = super#expression e in
      match e.pexp_desc with
      | Pexp_let (recursive, bindings, body) -> (
          let names = Names.of_code#expression body Names.nothing in
          match parted ~others:`Stays ~stays:(is_browsers ~others:`Stays) recursive bindings names with
          | _, [] -> e
          | staying, leaving ->
              let body = if staying = [] then body else { e with pexp_desc = Pexp_let (recursive, staying, body) } in
              { e with pexp_desc = Pexp_let (Nonrecursive, List.map (fun vb -> marked vb.pvb_expr) leaving, body) })
      | Pexp_letmodule (({ txt = Some name; _ } as id), m, body) -> (
          match Names.of_module (Names.of_code#expression body Names.nothing) name with
          | Some through when not (is_browsers ~others:`Stays name through.path) ->
              let alone = { e with pexp_desc = Pexp_letmodule (id, m, Ast_builder.Default.eunit ~loc:e.pexp_loc) } in
              { e with pexp_desc = Pexp_let (Nonrecursive, [ marked alone ], body) }
          | _ -> e)
      | _ -> e
  end

(* ---- the bindings of the file ---- *)

(* The walk goes from the last item to the first: [names] are those of what has been seen, [outside] what is named of a module
   from around it, [left] a place of something that did not stay. *)
type walk = { kept : structure; names : Names.t; outside : Names.t; left : location option }

let stand_ins ~loc names =
  let open Ast_builder.Default in
  let instead name = value_binding ~loc ~pat:(pvar ~loc name) ~expr:[%expr Only_on_the_server] in
  if names = [] then [] else [ pstr_value ~loc Nonrecursive (List.map instead names) ]

let rec walk ~always ~others items state = List.fold_right (step ~always ~others) items state

and step ~always ~others item state =
  let loc = item.pstr_loc in
  let own = Names.bound_by_item item in
  let visible = Names.together state.names state.outside in
  let past = { state with names = Names.without own state.names; outside = Names.without own state.outside } in
  let keep () = { past with kept = item :: state.kept; names = Names.before item state.names } in
  let leave () =
    let names = Names.(together (by_the_server (before item nothing)) past.names) in
    { past with kept = stand_ins ~loc own.values @ state.kept; names; left = Some loc }
  in
  let only_if needed = if needed then keep () else leave () in
  let around inner desc =
    { inner with kept = (if inner.kept = [] then state.kept else { item with pstr_desc = desc inner.kept } :: state.kept) }
  in
  let stays name users = List.mem name always || is_browsers ~others name users in
  let value_stays name = stays name (Names.of_value visible name) in
  let module_stays name =
    match Names.of_module visible name with Some through -> is_browsers ~others name through.path | None -> others = `Stays
  in
  match item.pstr_desc with
  | Pstr_value (recursive, bindings) ->
      let staying, leaving = parted ~others ~stays recursive bindings visible in
      let free bindings =
        let names = names_of_bindings bindings in
        if recursive = Recursive then Names.without own names else names
      in
      let staying_item = if staying = [] then [] else [ { item with pstr_desc = Pstr_value (recursive, staying) } ] in
      let left_names = (Names.bound_by_bindings leaving).values in
      {
        past with
        kept = staying_item @ stand_ins ~loc left_names @ state.kept;
        names = Names.(together (free staying) (together (by_the_server (free leaving)) past.names));
        left = (if leaving = [] then state.left else Some loc);
      }
  | Pstr_module ({ pmb_name = { txt = Some name; _ }; pmb_expr; _ } as binding) ->
      if not (module_stays name) then leave ()
      else
        let outside, others =
          match Names.of_module visible name with
          | None -> (Names.nothing, others)
          | Some { whole = { browser = Some _; _ }; inside; _ } -> (inside, `Stays)
          | Some { inside; _ } -> (inside, others)
        in
        let pmb_expr, names, left = in_module ~others ~outside pmb_expr in
        {
          past with
          kept = { item with pstr_desc = Pstr_module { binding with pmb_expr } } :: state.kept;
          names = Names.together names past.names;
          left = (if Option.is_some left then left else state.left);
        }
  | Pstr_recmodule _ -> only_if (List.exists module_stays own.modules)
  | Pstr_primitive _ | Pstr_class _ -> only_if (List.exists value_stays own.values)
  | Pstr_module _ | Pstr_eval _ -> only_if (others = `Stays)
  | Pstr_include ({ pincl_mod = { pmod_desc = Pmod_structure items; _ } as m; _ } as inclusion) ->
      around
        (walk ~always ~others items { state with kept = [] })
        (fun kept -> Pstr_include { inclusion with pincl_mod = { m with pmod_desc = Pmod_structure kept } })
  | Pstr_include { pincl_mod = { pmod_desc = Pmod_constraint ({ pmod_desc = Pmod_structure items; _ }, _); _ }; _ } ->
      refuse_if_left (walk ~always ~others items { state with kept = []; left = None }).left;
      { (keep ()) with outside = Names.unsure state.outside }
  | Pstr_include _ -> { (keep ()) with outside = Names.unsure state.outside }
  | Pstr_open ({ popen_expr = { pmod_desc = Pmod_structure items; _ } as m; _ } as opening) ->
      (* nobody outside of the file sees what it binds *)
      let inner = walk ~always ~others:`Leaves items { state with kept = []; outside = Names.nothing } in
      around { inner with outside = state.outside } (fun kept ->
          Pstr_open { opening with popen_expr = { m with pmod_desc = Pmod_structure kept } })
  | _ -> keep ()

(* A module without what the browser does not need of it, and the names of all of it. *)
and in_module ~others ~outside m =
  let walked items = walk ~always:[] ~others items { kept = []; names = Names.nothing; outside; left = None } in
  match m.pmod_desc with
  | Pmod_structure items ->
      let { kept; names; left; _ } = walked items in
      ({ m with pmod_desc = Pmod_structure kept }, names, left)
  | Pmod_constraint ({ pmod_desc = Pmod_structure items; _ }, _) ->
      refuse_if_left (walked items).left;
      (m, Names.of_code#module_expr m Names.nothing, None)
  | _ -> (m, Names.of_code#module_expr m Names.nothing, None)

(* A signature asks for all that it lists, so nothing can be taken out from behind it. *)
and refuse_if_left = function
  | None -> ()
  | Some place ->
      refuse place
        "the browser's part of this file uses this module, but not this of it, and the module's signature would keep it in the \
         browser's copy. Move it out of the module"

(* ---- the copy ---- *)

let without_marks =
  object (self)
    inherit Ast_traverse.map as super

    method! expression e =
      let not_marked e = not (Names.is_servers e) in
      match e.pexp_desc with
      | Pexp_apply (f, args) when List.exists (fun (_, arg) -> Names.is_servers arg) args -> (
          match List.filter (fun (_, arg) -> not_marked arg) args with
          | [] -> self#expression f
          | args -> super#expression { e with pexp_desc = Pexp_apply (f, args) })
      | Pexp_let (recursive, bindings, body) when List.exists (fun vb -> Names.is_servers vb.pvb_expr) bindings -> (
          match List.filter (fun vb -> not_marked vb.pvb_expr) bindings with
          | [] -> self#expression body
          | bindings -> super#expression { e with pexp_desc = Pexp_let (recursive, bindings, body) })
      | _ when Names.is_servers e -> refuse e.pexp_loc "this is the server's alone, and the browser's part of the file uses it"
      | _ -> super#expression e
  end

let make ~always ~others file =
  if others = `Stays && not (has_a_part_for_the_server file) then file
  else begin
    let file = mark_inner_lets#structure (refuse_what_a_caller_brings#structure ([], false) file) in
    let walked = walk ~always ~others file { kept = []; names = Names.nothing; outside = Names.nothing; left = None } in
    let copy = without_marks#structure walked.kept in
    let loc = Location.none in
    if Option.is_none walked.left then copy else [%stri type only_on_the_server = Only_on_the_server] :: copy
  end
