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

(* what is sent, as the type of the file says it *)
let sent ~at_name ~there loc =
  if at_name = "get" then Location.raise_errorf ~loc "fennec: nothing is sent with a `get`. What it is asked for is in its address: Conn.query conn \"page\"";
  if not there then
    Location.raise_errorf ~loc "fennec: the second plain argument of `%s` is what is sent. The file says what that is: type t = { name : string } [@@@@deriving model]" at_name;
  let loc = Location.none in
  [%expr Fennec.Fur.Action.sent codec conn]

(* each function knows the type of what [access] has proved, if that stands above it *)
let typed str =
  let of_one vb = match Tree.bound vb.pvb_pat with Some name when List.mem name methods -> { vb with pvb_expr = Called.typed ~from:Access_file.typed vb.pvb_expr } | _ -> vb in
  let rec go = function
    | [] -> []
    | item :: rest when Tree.defines Access_file.proof item -> item :: Tree.map_bindings of_one rest
    | item :: rest -> item :: go rest
  in
  go str

let limit_of name vb = Limit_of.take ~who:(let loc = Location.none in [%expr guard]) name vb.pvb_attributes
let limit_of_binding vb = match Tree.bound vb.pvb_pat with Some name when List.mem name methods -> limit_of name vb | _ -> []

let lower ~at str =
  let there = List.exists (fun item -> match item.pstr_desc with Pstr_type (_, types) -> List.exists (fun t -> t.ptype_name.txt = "t") types | _ -> false) str in
  let answer name vb =
    let loc = vb.pvb_pat.ppat_loc in
    let run =
      if Called.is_function vb.pvb_expr then Called.call ~at { name; plain = Access_file.proved :: (if Called.plain_arguments vb.pvb_expr = 2 then [ sent ~at_name:name ~there loc ] else []); conn = true; usage = usage name } vb.pvb_expr
      else (* one that is made already, as a sitemap is *) [%expr ignore [%e Access_file.proved]; [%e evar ~loc name] conn]
    in
    let run = if limit_of name vb = [] then run else [%expr [%e evar ~loc (Limit_of.of_ name)] conn (fun () -> [%e run])] in
    let some = function Some it -> [%expr Some [%e it]] | None -> [%expr None] in
    [%expr
      { Fennec.Web_app.on = [%e estring ~loc name]; doc = [%e some (Option.map (estring ~loc) (doc vb))]; takes = [%e some (Limit_of.max_body vb.pvb_attributes)]; run = (fun conn -> [%e run]) }]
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
    Limit_of.refuse_elsewhere ~but:methods str;
    let limits = List.concat_map (fun item -> match item.pstr_desc with Pstr_value (_, bindings) -> List.concat_map limit_of_binding bindings | _ -> []) str in
    let plainly = Tree.map_bindings (fun vb -> { vb with pvb_attributes = Limit_of.without vb.pvb_attributes }) in
    in_reach @ plainly (typed str) @ limits @ [ [%stri let serve = [%e elist ~loc answers]] ]
