open Ppxlib

(* what is not used is no warning: nobody has written this line *)
let opened ~loc expr = { popen_expr = expr; popen_override = Override; popen_loc = loc; popen_attributes = [] }
let names loc : Longident.t Loc.t = { txt = Lident "Fennec_names"; loc }

(* [Fennec] is the server's, [Fur] and [Paw] are packages: a file of that name would stand in front of them, or they in front of it *)
let taken = [ "Bson"; "Sift"; "Pulse"; "Form"; "Texts"; "Fur"; "Fennec"; "Paw" ]

let refuse_a_name_of_ours loc =
  let file = loc.loc_start.pos_fname in
  let name = String.capitalize_ascii (Filename.remove_extension (Filename.basename file)) in
  if List.mem name taken then
    Location.raise_errorf ~loc "fennec: `%s` is a name of Fennec, so nobody could reach this file. Say whose it is, as in %s_%s" name "order"
      (String.uncapitalize_ascii (Filename.basename file))

let open_ str =
  match str with
  | [] -> []
  | first :: _ ->
    refuse_a_name_of_ours first.pstr_loc;
    let loc = Location.none in
    { pstr_desc = Pstr_open (opened ~loc (Ast_builder.Default.pmod_ident ~loc (names loc))); pstr_loc = loc } :: str

let open_intf signature =
  let loc = Location.none in
  { psig_desc = Psig_open (opened ~loc (names loc)); psig_loc = loc } :: signature
