open Ppxlib
open Fur_ppx_rules

type t = { template : string; styles : string; script : string }

let none = { template = ""; styles = ""; script = "" }

let arguments shared str =
  let open Ast_builder.Default in
  let loc = Location.none in
  let ident path = pexp_ident ~loc { txt = Longident.parse path; loc } in
  let slot name shared =
    if List.exists (Tree.defines name) str then [ (Labelled name, ident name) ] else if shared = "" then [] else [ (Labelled name, ident shared) ]
  in
  slot "styles" shared.styles @ slot "template" shared.template @ slot "missing" ""
