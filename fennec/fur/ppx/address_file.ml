open Ppxlib
open Ast_builder.Default

(** A [.ml] file of an app is an address for machines: JSON, a feed, a download, a webhook. It says what happens for a method of HTTP,
    [let get conn = Conn.json conn …], [let delete ~id conn = …]; what is labelled is a part of the address. The comment for the docs above
    such a function is what an API says of it. *)

let methods = [ "get"; "post"; "put"; "delete"; "patch" ]

let rec parts = function
  | { pexp_desc = Pexp_function (params, _, _); _ } ->
    List.filter_map (fun p -> match p.pparam_desc with Pparam_val (Labelled part, None, _) -> Some (part, p.pparam_loc) | _ -> None) params
  | { pexp_desc = Pexp_constraint (inner, _); _ } -> parts inner
  | _ -> []

let doc vb =
  List.find_map
    (fun attribute ->
      match (attribute.attr_name.txt, attribute.attr_payload) with
      | "ocaml.doc", PStr [ { pstr_desc = Pstr_eval ({ pexp_desc = Pexp_constant (Pconst_string (text, _, _)); _ }, _); _ } ] ->
        Some (String.concat " " (List.filter (( <> ) "") (String.split_on_char ' ' (String.map (function '\n' -> ' ' | c -> c) text))))
      | _ -> None)
    vb.pvb_attributes

(* no place, so that nobody is told of an open that they don't use *)
let in_reach =
  let loc = Location.none in
  [%str
    open! Fennec
    module Conn = Paw.Conn
    module Http = Paw.Http
    module Cookie = Paw.Cookie
    module Action = Fennec.Fur.Action
    module Respond = Fennec.Fur.Respond
    module _ = Conn
    module _ = Http
    module _ = Cookie
    module _ = Action
    module _ = Respond]

let lower ~at str =
  let answer name vb =
    let loc = vb.pvb_pat.ppat_loc in
    let argument (part, loc) =
      if List.mem part at then (Labelled part, [%expr Fennec.Web_app.part conn [%e estring ~loc part]])
      else
        Location.raise_errorf ~loc "fennec: `%s` asks for ~%s, but %s" name part
          (match at with
          | [] -> "this address has no part that changes. A folder or a file with an underscore behind its name is one: orders/id_.ml"
          | at -> "this address has " ^ String.concat " and " (List.map (( ^ ) "~") at))
    in
    let run = pexp_apply ~loc (evar ~loc name) (List.map argument (parts vb.pvb_expr) @ [ (Nolabel, [%expr conn]) ]) in
    [%expr ([%e estring ~loc name], [%e match doc vb with Some text -> [%expr Some [%e estring ~loc text]] | None -> [%expr None]], fun conn -> [%e run])]
  in
  let of_item item =
    match item.pstr_desc with
    | Pstr_value (_, bindings) ->
      List.filter_map (fun vb -> match vb.pvb_pat.ppat_desc with Ppat_var { txt; _ } when List.mem txt methods -> Some (answer txt vb) | _ -> None) bindings
    | _ -> []
  in
  match (str, List.concat_map of_item str) with
  | [], _ -> []
  | first :: _, [] ->
    let loc = { first.pstr_loc with loc_end = first.pstr_loc.loc_start } in
    Location.raise_errorf ~loc "fennec: a .ml file in web/apps/ is an address for machines and says what it does there: let get conn = Conn.json conn …, or post, put, \
       delete, patch. What several pages compute is in lib/, what is a part of a page in web/components/"
  | _, answers ->
    let loc = Location.none in
    in_reach @ str @ [ [%stri let serve = [%e elist ~loc answers]] ]
