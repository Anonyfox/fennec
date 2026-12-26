open Ppxlib
open Ast_builder.Default
open Fennec_layout
module Names = Fennec_pulse_sift_ppx_rules.App_names

let locate ~loc file =
  match Facts.locate file with
  | Some place -> place
  | None -> Location.raise_errorf ~loc "fennec: %s belongs to no app: there is no %s in a folder above it. `fennec` writes the rule for that into .fennec/app.dune" file Facts.file

let known = Hashtbl.create 1

let facts folder =
  match Hashtbl.find_opt known folder with
  | Some facts -> facts
  | None ->
    let facts = Facts.of_string (In_channel.with_open_bin (Filename.concat folder Facts.file) In_channel.input_all) in
    Hashtbl.add known folder facts;
    facts

(* nobody has written these lines, so nobody is told of them *)
let loc = Location.none
let opened path = pstr_open ~loc (open_infos ~loc ~expr:(pmod_ident ~loc { txt = path; loc }) ~override:Override)
let open_fur = function [] -> [] | str -> opened (Lident "Fennec_fur") :: str
let open_names = function [] -> [] | str -> opened (Lident "Fennec_names") :: str

let uncover (facts : Facts.t) = function
  | [] -> []
  | str ->
    let from_shared name = pstr_module ~loc (module_binding ~loc ~name:{ txt = Some name; loc } ~expr:(pmod_ident ~loc { txt = Ldot (Lident "Shared", name); loc })) in
    List.map from_shared facts.names @ str

let settings =
  List.filter_map (fun item ->
      match item.pstr_desc with
      | Pstr_value (Nonrecursive, [ { pvb_pat = { ppat_desc = Ppat_var { txt; _ }; _ }; pvb_expr = value; _ } ]) -> (
        match (txt, value.pexp_desc) with
        | "base", Pexp_constant _ | "static", Pexp_construct (_, None) -> None
        | "lang", Pexp_constant _ ->
          let set = pexp_ident ~loc { txt = Ldot (Lident "Head", "lang"); loc } in
          Some (pstr_value ~loc Nonrecursive [ value_binding ~loc ~pat:(punit ~loc) ~expr:(pexp_apply ~loc set [ (Nolabel, value) ]) ])
        | _ -> Some item)
      | _ -> Some item)

let interface signature =
  match signature with
  | [] -> []
  | first :: _ -> (
    let file = first.psig_loc.loc_start.pos_fname in
    let folder, path = locate ~loc:first.psig_loc file in
    let browser = (facts folder).side = In_the_browser in
    match Place.of_path path with
    | Error why -> Location.raise_errorf ~loc:first.psig_loc "fennec: %s" why
    | Ok Made -> signature
    | Ok (On_the_server | Email) when browser -> []
    | Ok (Method | Page _) when browser && not (Sys.file_exists (Filename.remove_extension file ^ ".mlx")) -> []
    | Ok (Component | Method | Email | Page _) ->
      let fur = psig_open ~loc (open_infos ~loc ~expr:{ txt = Lident "Fennec_fur"; loc } ~override:Override) in
      fur :: Names.open_intf signature
    | Ok _ -> Names.open_intf signature)
