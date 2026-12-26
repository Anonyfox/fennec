open Ppxlib
open Fur_ppx_rules

type t = { template : string; styles : string; script : string }

let frame shared str =
  let open Ast_builder.Default in
  let loc = Location.none in
  let ident path = pexp_ident ~loc { txt = Longident.parse path; loc } in
  let slot name shared =
    if List.exists (Tree.defines name) str then [ (Labelled name, ident name) ] else [ (Labelled name, ident shared) ]
  in
  let missing = if List.exists (Tree.defines "missing") str then [ (Labelled "missing", ident "missing") ] else [] in
  pexp_apply ~loc [%expr Fennec.Fur.Handler.frame] (slot "styles" shared.styles @ slot "template" shared.template @ [ (Labelled "around", [%expr around]) ] @ missing @ [ (Nolabel, [%expr ()]) ])

let answering shared str answer =
  let loc = Location.none in
  [%stri
    let serve around conn =
      let frame = [%e frame shared str] in
      Fennec.Fur.Handler.answering frame conn (fun () -> [%e answer])]
