open Ppxlib
open Ast_builder.Default
open Fennec_layout
module Names = Fennec_pulse_sift_ppx_rules.App_names

let locate ~loc file =
  match Facts.locate file with
  | Some place -> place
  | None -> Location.raise_errorf ~loc "fennec: %s belongs to no app: there is no %s in a folder above it. `fennec` writes the rule for that into .fennec/app.dune" file Facts.side_file

let read folder file = In_channel.with_open_bin (Filename.concat folder file) In_channel.input_all
let side folder = Facts.side_of (read folder Facts.side_file)
(* the server has none *)
let is_unseen folder path = Reached.is_unseen (read folder Reached.file) (String.concat "/" path)
let facts folder = Facts.of_string (read folder Facts.file)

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

(* what the server's functions of a page, a method or a component say of Fennec without a word in front, [Fennec.In_reach] and those of a request *)
let in_reach = [ "Accounts"; "Mail"; "Conn"; "Http"; "Cookie"; "Action"; "Respond" ]

let refuse_a_name_in_reach ~loc str =
  let name = String.capitalize_ascii (Fur_ppx_rules.Tree.name_of_file str) in
  if List.mem name in_reach then
    Location.raise_errorf ~loc "fennec: `%s` is Fennec's in an `access`, a `load` or a `call`, so this file could not be reached there. Say whose it is, as in order_%s" name (String.uncapitalize_ascii name)

let here ~app ~file says =
  let what =
    match says with
    | `Shows -> [%expr Fennec.Of_files.Shows (guard, make)]
    | `Serves -> [%expr Fennec.Of_files.Serves (guard, serve)]
    | `Answers -> [%expr Fennec.Of_files.Answers (guard, serve)]
    | `Frames -> [%expr Fennec.Of_files.Frames (guard, make, lang)]
    | `Explains -> [%expr Fennec.Of_files.Explains make]
  in
  [ [%stri let () = Fennec.Of_files.here [%e estring ~loc (app ^ "/" ^ Filename.remove_extension file)] [%e what]] ]

let settings =
  List.filter_map (fun item ->
      match item.pstr_desc with
      | Pstr_value (Nonrecursive, [ { pvb_pat = { ppat_desc = Ppat_var { txt; _ }; _ }; pvb_expr = value; _ } ]) -> (
        match (txt, value.pexp_desc) with
        | "base", Pexp_constant _ | "static", Pexp_construct (_, None) -> None
        | "lang", _ -> None
        | _ -> Some item)
      | _ -> Some item)

let lang str =
  let said = List.find_map (fun item -> match item.pstr_desc with Pstr_value (_, vbs) -> List.find_opt (Fur_ppx_rules.Tree.binds "lang") vbs | _ -> None) str in
  let body =
    match said with
    | None -> [%expr None]
    | Some { pvb_expr = { pexp_desc = Pexp_constant (Pconst_string _); _ } as lang; _ } -> [%expr Some [%e lang]]
    | Some { pvb_expr = { pexp_desc = Pexp_function _; _ } as ask; _ } ->
      [%expr
        let open Fennec.In_reach in
        [%e ask] ()]
    | Some vb ->
      Location.raise_errorf ~loc:vb.pvb_loc
        "fennec: `lang` is the language of this app, let lang = \"de\", or asks what the visitor has chosen, let lang () = Option.bind (Accounts.me ()) Profile.lang. Where it says None, or nothing says it, it is \
         the one of the browser"
  in
  [%stri let lang () : string option = [%e body]]

let interface signature =
  match signature with
  | [] -> []
  | first :: _ -> (
    let file = first.psig_loc.loc_start.pos_fname in
    let folder, path = locate ~loc:first.psig_loc file in
    let browser = side folder = In_the_browser in
    match Place.of_path path with
    | Error why -> Location.raise_errorf ~loc:first.psig_loc "fennec: %s" why
    | Ok Made -> signature
    | Ok (On_the_server | Migration | Seed | Email) when browser -> []
    | Ok Component when browser && is_unseen folder path -> []
    | Ok (Page _) when browser && not (Sys.file_exists (Filename.remove_extension file ^ ".mlx")) -> []
    | Ok (Component | Method | Publication | Email | Page _) ->
      let fur = psig_open ~loc (open_infos ~loc ~expr:{ txt = Lident "Fennec_fur"; loc } ~override:Override) in
      fur :: Names.open_intf signature
    | Ok _ -> Names.open_intf signature)
