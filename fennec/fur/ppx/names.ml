open Ppxlib
module Table = Map.Make (String)

type use = { place : location; sure : bool }
type users = { browser : use option; server : bool }

type t = { values : users Table.t; modules : through Table.t }
and through = { path : users; whole : users; inside : t }

type bound = { values : string list; modules : string list }

let nobody = { browser = None; server = false }
let nothing : t = { values = Table.empty; modules = Table.empty }

let either a b =
  let browser = match (a.browser, b.browser) with Some { sure = true; _ }, _ | _, None -> a.browser | _ -> b.browser in
  { browser; server = a.server || b.server }

let rec together (a : t) (b : t) : t =
  let same_module _ a b =
    Some { path = either a.path b.path; whole = either a.whole b.whole; inside = together a.inside b.inside }
  in
  { values = Table.union (fun _ a b -> Some (either a b)) a.values b.values; modules = Table.union same_module a.modules b.modules }

let rec change f (names : t) : t =
  let of_module m = { path = f m.path; whole = f m.whole; inside = change f m.inside } in
  { values = Table.map f names.values; modules = Table.map of_module names.modules }

let by_the_server = change (fun users -> { browser = None; server = users.server || Option.is_some users.browser })

let unsure =
  change (fun users -> { users with browser = Option.map (fun use -> { use with sure = false }) users.browser })

let of_value (names : t) name = Option.value (Table.find_opt name names.values) ~default:nobody
let of_module (names : t) name = Table.find_opt name names.modules

(* ---- what is bound ---- *)

let bound_by_pattern pattern =
  (object
     inherit [bound] Ast_traverse.fold as super

     method! pattern p bound =
       super#pattern p
         (match p.ppat_desc with
         | Ppat_var { txt; _ } | Ppat_alias (_, { txt; _ }) -> { bound with values = txt :: bound.values }
         | Ppat_unpack { txt = Some name; _ } -> { bound with modules = name :: bound.modules }
         | _ -> bound)
  end)
    #pattern
    pattern
    { values = []; modules = [] }

let both (a : bound) (b : bound) = { values = a.values @ b.values; modules = a.modules @ b.modules }
let all_bound f = List.fold_left (fun bound x -> both bound (f x)) { values = []; modules = [] }
let bound_by_bindings = all_bound (fun vb -> bound_by_pattern vb.pvb_pat)

let bound_by_item item =
  let named { pmb_name; _ } = Option.to_list pmb_name.txt in
  match item.pstr_desc with
  | Pstr_value (_, bindings) -> bound_by_bindings bindings
  | Pstr_primitive { pval_name; _ } -> { values = [ pval_name.txt ]; modules = [] }
  | Pstr_class classes -> { values = List.map (fun c -> c.pci_name.txt) classes; modules = [] }
  | Pstr_module binding -> { values = []; modules = named binding }
  | Pstr_recmodule bindings -> { values = []; modules = List.concat_map named bindings }
  | _ -> { values = []; modules = [] }

let without (bound : bound) (names : t) : t =
  { values = List.fold_right Table.remove bound.values names.values; modules = List.fold_right Table.remove bound.modules names.modules }

(* ---- the server's part of an expression ---- *)

let mark = "fennec.server"

let servers e =
  let loc = e.pexp_loc in
  Ast_builder.Default.(pexp_extension ~loc ({ txt = mark; loc }, PStr [ pstr_eval ~loc e [] ]))

let is_servers e = match e.pexp_desc with Pexp_extension ({ txt; _ }, _) -> txt = mark | _ -> false

(* ---- what is named ---- *)

let one_module name through : t = { nothing with modules = Table.singleton name through }
let browser place = { browser = Some { place; sure = true }; server = false }

let rec by_path place (path : Longident.t) inside =
  match path with
  | Lident name -> one_module name { path = browser place; whole = nobody; inside }
  | Ldot (path, name) -> by_path place path (by_path place (Lident name) inside)
  | Lapply (made, argument) -> together (as_a_whole place made) (as_a_whole place argument)

and as_a_whole place (path : Longident.t) =
  match path with
  | Lident name -> one_module name { path = browser place; whole = browser place; inside = nothing }
  | Ldot (path, name) -> by_path place path (as_a_whole place (Lident name))
  | Lapply (made, argument) -> together (as_a_whole place made) (as_a_whole place argument)

let value { txt; loc } =
  let named name : t = { nothing with values = Table.singleton name (browser loc) } in
  match txt with Lident name -> named name | Ldot (path, name) -> by_path loc path (named name) | Lapply _ -> nothing

(* What follows an [open]: each of its names may be the opened module's. *)
let opened { txt; loc } after =
  let after = unsure after in
  together after (by_path loc txt after)

let is_recursive item =
  match item.pstr_desc with Pstr_value (Recursive, _) | Pstr_recmodule _ | Pstr_class _ -> true | _ -> false

let is_markup e = List.exists (fun a -> a.attr_name.txt = "JSX") e.pexp_attributes

let of_code =
  object (self)
    inherit [t] Ast_traverse.fold as super

    (* an attribute is no code *)
    method! attribute _ names = names

    (* a type, a field, a constructor: only the module it is taken from counts *)
    method! longident_loc { txt; loc } names =
      match txt with Ldot (path, _) -> together names (by_path loc path nothing) | Lident _ | Lapply _ -> names

    method! expression e names =
      let of_expression e = self#expression e nothing in
      match e.pexp_desc with
      | Pexp_ident id | Pexp_new id -> together names (value id)
      | Pexp_apply ({ pexp_desc = Pexp_ident { txt = Lident _; _ }; _ }, args) when is_markup e ->
          (* <code>: an element, and not the value of that name *)
          List.fold_right (fun (_, arg) names -> self#expression arg names) args names
      | Pexp_extension (_, PStr items) when is_servers e -> together names (by_the_server (self#structure items nothing))
      | Pexp_let (recursive, bindings, body) ->
          let own = bound_by_bindings bindings in
          let of_bindings = List.fold_right self#value_binding bindings nothing in
          let of_bindings = if recursive = Recursive then without own of_bindings else of_bindings in
          together names (together of_bindings (without own (of_expression body)))
      | Pexp_function (params, returns, body) ->
          let rec from = function
            | [] -> self#function_body body (self#option self#type_constraint returns nothing)
            | { pparam_desc = Pparam_val (_, default, pattern); _ } :: rest ->
                self#option self#expression default (self#pattern pattern (without (bound_by_pattern pattern) (from rest)))
            | { pparam_desc = Pparam_newtype _; _ } :: rest -> from rest
          in
          together names (from params)
      | Pexp_for (pattern, first, last, _, body) ->
          self#expression first (self#expression last (together names (without (bound_by_pattern pattern) (of_expression body))))
      | Pexp_letmodule ({ txt; _ }, m, body) ->
          self#module_expr m (together names (without { values = []; modules = Option.to_list txt } (of_expression body)))
      | Pexp_letop { let_; ands; body } ->
          let bindings = let_ :: ands in
          let own = all_bound (fun b -> bound_by_pattern b.pbop_pat) bindings in
          let binding b names =
            together (value { b.pbop_op with txt = Lident b.pbop_op.txt }) (self#pattern b.pbop_pat (self#expression b.pbop_exp names))
          in
          List.fold_right binding bindings (together names (without own (of_expression body)))
      | Pexp_open (declaration, body) -> together names (self#open_in_front declaration.popen_expr (of_expression body))
      | _ -> super#expression e names

    method! case { pc_lhs; pc_guard; pc_rhs } names =
      let own = self#option self#expression pc_guard (self#expression pc_rhs nothing) in
      self#pattern pc_lhs (together names (without (bound_by_pattern pc_lhs) own))

    method! class_expr c names =
      super#class_expr c (match c.pcl_desc with Pcl_constr (id, _) -> together names (value id) | _ -> names)

    method! module_expr m names =
      match m.pmod_desc with
      | Pmod_ident { txt; loc } -> together names (as_a_whole loc txt)
      | Pmod_functor (parameter, body) ->
          let own = match parameter with Named ({ txt = Some name; _ }, _) -> [ name ] | Named _ | Unit -> [] in
          self#functor_parameter parameter (together names (without { values = []; modules = own } (self#module_expr body nothing)))
      | _ -> super#module_expr m names

    method! structure items names = together names (List.fold_right self#before items nothing)

    method before item after =
      match item.pstr_desc with
      | Pstr_open { popen_expr; _ } -> self#open_in_front popen_expr after
      | Pstr_include { pincl_mod = { pmod_desc = Pmod_structure items; _ }; _ } -> List.fold_right self#before items after
      | Pstr_include { pincl_mod; _ } -> self#module_expr pincl_mod (unsure after)
      | _ ->
          let own = bound_by_item item in
          let names = self#structure_item item nothing in
          together (if is_recursive item then without own names else names) (without own after)

    method private open_in_front m after =
      match m.pmod_desc with
      | Pmod_ident path -> opened path after
      | Pmod_structure items -> List.fold_right self#before items after
      | _ -> self#module_expr m (unsure after)
  end

let before item after = of_code#before item after
let of_code = (of_code :> t Ast_traverse.fold)
