open Ppxlib
open Fur_ppx_rules
open Ast_builder.Default

let methods = [ "get"; "post"; "put"; "delete"; "patch" ]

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
    open! Fennec.In_reach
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

let usage name = Printf.sprintf "let %s ~conn () = Conn.json conn …, or let %s ~id ~conn order = … with what `access ~id` has proved" name name

(* each function knows the type of what [access] has proved, if that stands above it *)
let typed str =
  let of_one vb = match Tree.bound vb.pvb_pat with Some name when List.mem name methods -> { vb with pvb_expr = Called.typed ~from:Access_file.typed vb.pvb_expr } | _ -> vb in
  let rec go = function
    | [] -> []
    | item :: rest when Tree.defines Access_file.proof item -> item :: Tree.map_bindings of_one rest
    | item :: rest -> item :: go rest
  in
  go str

let lower ~at str =
  let answer name vb =
    let loc = vb.pvb_pat.ppat_loc in
    let run =
      if Called.is_function vb.pvb_expr then Called.call ~at { name; plain = [ Access_file.proved ]; conn = true; usage = usage name } vb.pvb_expr
      else (* one that is made already, as a sitemap is *) [%expr ignore [%e Access_file.proved]; [%e evar ~loc name] conn]
    in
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
    Location.raise_errorf ~loc "fennec: a .ml file in web/apps/ is an address for machines and says what it does there: let get ~conn () = Conn.json conn …, or post, put, \
       delete, patch. What several pages compute is in lib/, what is a part of a page in web/components/"
  | _, answers ->
    let loc = Location.none in
    in_reach @ typed str @ [ [%stri let serve = [%e elist ~loc answers]] ]
