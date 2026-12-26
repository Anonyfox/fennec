open Ppxlib
open Fur_ppx_rules

type t = { template : string; styles : string; layout : string option; lost : string option; script : string }

let frame shared str =
  let open Ast_builder.Default in
  let loc = Location.none in
  let ident path = pexp_ident ~loc { txt = Longident.parse path; loc } in
  let slot name shared =
    if List.exists (Tree.defines name) str then [ (Labelled name, ident name) ] else [ (Labelled name, ident shared) ]
  in
  let layout = match shared.layout with Some path -> [ (Labelled "layout", ident path) ] | None -> [] in
  let missing =
    match shared.lost with
    | _ when List.exists (Tree.defines "missing") str -> [ (Labelled "missing", ident "missing") ]
    | Some path -> [ (Labelled "missing", [%expr fun () -> Fur.comp ~cid:"missing" [%e ident path]]) ]
    | None -> []
  in
  pexp_apply ~loc [%expr Fennec.Fur.Handler.frame] (slot "styles" shared.styles @ slot "template" shared.template @ layout @ missing @ [ (Nolabel, [%expr ()]) ])

let answering shared str answer =
  let loc = Location.none in
  [%stri
    let serve conn =
      let frame = [%e frame shared str] in
      Fennec.Fur.Handler.answering frame conn (fun () -> [%e answer])]
