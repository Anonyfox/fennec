open Ppxlib

let meant = Fennec_layout.Place.meant

let uses str =
  let found = Hashtbl.create 16 in
  let visit =
    object
      inherit Ast_traverse.iter as super

      method! longident_loc name =
        (match name.txt with Lident name -> Hashtbl.replace found name () | _ -> ());
        super#longident_loc name
    end
  in
  visit#structure str;
  Hashtbl.mem found

let refuse ~known str =
  let defined name = List.exists (Fur_ppx_rules.Tree.defines name) str in
  let is_used = lazy (uses str) in
  let look vb =
    match vb.pvb_pat.ppat_desc with
    | (Ppat_var { txt = name; loc } | Ppat_constraint ({ ppat_desc = Ppat_var { txt = name; loc }; _ }, _)) when not (List.mem name known) -> (
      match meant (List.filter (fun one -> not (defined one)) known) name with
      | Some one when not (Lazy.force is_used name) ->
        Location.raise_errorf ~loc "fennec: `%s` is used nowhere, and Fennec does not know it. Is it `%s`?" name one
      | _ -> ())
    | _ -> ()
  in
  List.iter (fun item -> match item.pstr_desc with Pstr_value (_, vbs) -> List.iter look vbs | _ -> ()) str

(* those that a definition can have *)
let attributes = [ "workflow"; "cron"; "every"; "after"; "before"; "always"; "limit"; "max_body"; "background"; "by_hand" ]

let refuse_attributes str =
  let look attribute =
    let { txt = name; loc } = attribute.attr_name in
    if not (List.mem name attributes) then
      Option.iter (fun one -> Location.raise_errorf ~loc "fennec: nobody knows [@%s], so it would do nothing. Is it [@%s]?" name one) (meant attributes name)
  in
  let of_binding vb = List.iter look (vb.pvb_attributes @ vb.pvb_expr.pexp_attributes) in
  let of_item item =
    match item.pstr_desc with
    | Pstr_value (_, vbs) -> List.iter of_binding vbs
    | Pstr_extension ((_, PStr [ { pstr_desc = Pstr_value (_, vbs); _ } ]), more) -> List.iter look more; List.iter of_binding vbs
    | _ -> ()
  in
  List.iter of_item str
