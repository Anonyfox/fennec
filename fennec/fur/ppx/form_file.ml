open Ppxlib
open Fur_ppx_rules

type chrome = { template : string; styles : string }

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
  let open Ast_builder.Default in
  let loc = Location.none in
  let declares name = List.exists (Tree.defines name) str in
  let ident path = pexp_ident ~loc { txt = Longident.parse path; loc } in
  (* the file's own [let template] and [let styles] come first, and then those of the whole folder *)
  let slot name shared = if declares name then [ (Labelled name, ident name) ] else if shared = "" then [] else [ (Labelled name, ident shared) ] in
  let chrome = slot "styles" chrome.styles @ slot "template" chrome.template in
  let html ?(status = []) conn_e view_e =
    pexp_apply ~loc [%expr Fennec.Fur.Handler.html] (status @ chrome @ [ (Nolabel, conn_e); (Nolabel, view_e) ])
  in
  let extra =
    [ [%stri
        let get conn =
          (* the same flash every page reads ([Fur.flash]): taken out of the session as this page renders *)
          let flash = Fur.flash () in
          [%e html [%expr conn] [%expr view (Fennec.Fur.Form.ctx ~conn ~flash ?alert:(Fur.alert ()) ~errors:[] ())]]];
      [%stri
        let post conn =
          let rerender errs = [%e pexp_apply ~loc [%expr Fennec.Fur.Form.again_html] (chrome @ [ (Nolabel, [%expr conn]); (Nolabel, [%expr errs]); (Nolabel, [%expr view]) ])] in
          match Fennec.Fur.Form.read codec conn with
          | Error errs -> rerender errs
          | Ok t -> (
            match Fennec.Fur.Form.submitting (fun () -> submit conn t) with
            | Fennec.Fur.Form.Again errs -> rerender errs
            | Fennec.Fur.Form.Redirect { url; flash; alert } -> Fennec.Fur.Handler.redirect conn url ?flash ?alert
            | Fennec.Fur.Form.Page v -> [%e html [%expr conn] [%expr v]])];
      [%stri
        let serve conn =
          (* per-request seed + Head isolation, and the request's URL as the view's ambient router *)
          Fennec.Fur.Handler.scope conn @@ fun () ->
          (* a record that isn't there (or isn't there for this caller) — raised by the view or by the
             workflow a submit calls — is a 404 in the handler's own chrome, never a 500 *)
          try match Paw.Conn.meth conn with Paw.Http.POST -> post conn | _ -> get conn
          with Fennec.Fur.Handler.Missing ->
            [%e html ~status:[ (Labelled "status", [%expr 404]) ] [%expr conn]
                  (if declares "missing" then [%expr missing ()] else [%expr Fennec.Fur.Handler.missing_view ()])]] ]
  in
  (* alias Form so the view's `Form.ctx`/`Form.flash`/`Form.error`/… resolve: the handler lib opens
     CORE Fur (which has no Form — the client mirror needs core Fur, as Fennec.Fur.Form is native-only).
     Dropped in the client build (the strip above keeps only `type t`). *)
  [%stri module Form = Fennec.Fur.Form] :: (Tree.map_bindings of_submit str @ extra)

let lower ~browser ~chrome str = if browser then of_the_browser str else of_the_server ~chrome str
