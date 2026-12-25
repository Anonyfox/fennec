open Ppxlib

let ident e = match e.pexp_desc with Pexp_ident { txt; _ } -> Some (String.concat "." (Longident.flatten_exn txt)) | _ -> None
let head e = match e.pexp_desc with Pexp_apply (f, _) -> ident f | _ -> None
let is_jsx e = List.exists (fun a -> a.attr_name.txt = "JSX") e.pexp_attributes

let rec elements e =
  match e.pexp_desc with
  | Pexp_construct ({ txt = Lident "[]"; _ }, None) -> Some []
  | Pexp_construct ({ txt = Lident "::"; _ }, Some { pexp_desc = Pexp_tuple [ first; rest ]; _ }) ->
    Option.map (fun rest -> first :: rest) (elements rest)
  | _ -> None

let bound pattern =
  match pattern.ppat_desc with
  | Ppat_var { txt; _ } | Ppat_constraint ({ ppat_desc = Ppat_var { txt; _ }; _ }, _) -> Some txt
  | _ -> None

let binds name vb = bound vb.pvb_pat = Some name
let defines name item = match item.pstr_desc with Pstr_value (_, vbs) -> List.exists (binds name) vbs | _ -> false

let map_bindings f =
  List.map (fun item ->
      match item.pstr_desc with
      | Pstr_value (recursive, vbs) -> { item with pstr_desc = Pstr_value (recursive, List.map f vbs) }
      | _ -> item)

let warning ~loc name text =
  let open Ast_builder.Default in
  attribute ~loc ~name:{ txt = name; loc } ~payload:(PStr [ pstr_eval ~loc (estring ~loc text) [] ])

let file str =
  let named item = match item.pstr_loc.loc_start.pos_fname with "" | "_none_" -> None | file -> Some file in
  Option.value (List.find_map named str) ~default:""

let name_of_file str = Filename.(remove_extension (basename (file str)))
