open Ppxlib
open Fur_ppx_rules

(* [load] finds what a request is about without a word in front: Fennec's modules, [Conn], [Http] and [Cookie], and the verbs of
   its answer. [Paw] is not opened, since its type [t] would take the place of the payload's. *)
let of_load ~browser vb =
  if not (Tree.binds "load" vb) then vb
  else
    (* no place, so that nobody is told of an open that they don't use *)
    let loc = Location.none in
    let load =
      if browser then For_the_server.only vb.pvb_expr
      else
        [%expr
          let open Fennec in
          let module Conn = Paw.Conn in
          let module Http = Paw.Http in
          let module Cookie = Paw.Cookie in
          let open Fennec_fur_handler.Handler in
          [%e vb.pvb_expr]]
    in
    { vb with pvb_expr = load }

let lower ~browser ~chrome str =
  let open Ast_builder.Default in
  let loc = Location.none in
  let name = estring ~loc (Tree.name_of_file str) in
  let str, actions = Action_file.lower ~browser str in
  let entry =
    if browser then
      [%stri
        let boot () =
          Fur_csr.start_page ~into:Fennec_fur_handler.Handler.root (fun () -> view (Fennec_fur_handler.Handler.payload codec ~name:[%e name]))]
    else
      let serve = [%expr Fennec.Fur.Handler.serve ~name:[%e name] ~codec ~load ~view] in
      let serve = if chrome.Chrome.script = "" then serve else [%expr [%e serve] ~script:[%e estring ~loc chrome.script]] in
      let chrome = Chrome.arguments chrome str in
      let serve = pexp_apply ~loc serve chrome in
      [%stri let serve conn = [%e Action_file.around ~chrome actions serve] conn]
  in
  Tree.map_bindings (of_load ~browser) str @ [ entry ]
