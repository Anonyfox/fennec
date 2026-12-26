open Ppxlib
open Fur_ppx_rules

(* [submit] finds what a request is about without a word in front, as a handler's [load] does, and the verbs of a form's answer *)
let of_submit vb =
  if not (Tree.binds "submit" vb) then vb
  else
    (* no place, so that nobody is told of an open that they don't use *)
    let loc = Location.none in
    let submit =
      [%expr
        let open Fennec in
        let module Conn = Paw.Conn in
        let module Http = Paw.Http in
        let module Cookie = Paw.Cookie in
        let open Fennec.Fur.Form in
        [%e vb.pvb_expr]]
    in
    { vb with pvb_expr = submit }

let of_the_browser = List.filter (fun item -> match item.pstr_desc with Pstr_type _ -> true | _ -> false)

let of_the_server ~chrome str =
  let loc = Location.none in
  let str, actions = Action_file.lower ~browser:false str in
  let chrome = Chrome.arguments chrome str in
  let serve = Ast_builder.Default.pexp_apply ~loc [%expr Fennec.Fur.Form.serve ~codec ~view ~submit] chrome in
  (* the libraries of handlers open Fur, whose browser half has no [Form]: the view finds it here *)
  [%stri module Form = Fennec.Fur.Form] :: (Tree.map_bindings of_submit str @ [ [%stri let serve conn = Fennec.Who.before guard [%e Action_file.around ~chrome actions serve] conn] ])

let lower ~browser ~chrome str = if browser then of_the_browser str else of_the_server ~chrome str
