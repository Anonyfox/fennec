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

let lower ~browser str =
  let open Ast_builder.Default in
  let loc = Location.none and name = Tree.name_of_file str in
  let key = estring ~loc ("handler:" ^ name) and bundle = estring ~loc ("/_handlers/" ^ name ^ "/main.js") in
  let extra =
    if browser then
      [ [%stri let boot () =
          Fur_csr.start_page (fun () -> view (Fennec_fur_handler.Handler.payload codec ~key:[%e key])) ] ]
    else
      [ [%stri let serve conn =
          Fennec.Fur.Data.with_context @@ fun () ->   (* per-request seed + Head isolation for this render *)
          Paw.Conn.with_current conn @@ fun () ->   (* the components' fetchers ask whose request it is *)
          match load conn with
          | Fennec_fur_handler.Handler.Render p ->
              Fennec.Fur.Handler.respond conn
                (Fennec_fur_handler.Handler.render_doc ~key:[%e key] ~codec ~bundle:[%e bundle] p view)
          | Fennec_fur_handler.Handler.Html p ->
              Fennec.Fur.Handler.respond conn (Fennec_fur_handler.Handler.render_static (view p))
          | Fennec_fur_handler.Handler.Json s -> Paw.Conn.json conn s
          | Fennec_fur_handler.Handler.Text s -> Paw.Conn.text conn s
          | Fennec_fur_handler.Handler.Redirect u -> Paw.Conn.redirect conn u
          | Fennec_fur_handler.Handler.Not_found -> Paw.Conn.text ~status:404 conn "Not found"
          | Fennec_fur_handler.Handler.Error s -> Paw.Conn.text ~status:s conn ("Error " ^ string_of_int s) ] ]
  in
  Tree.map_bindings (of_load ~browser) str @ extra

