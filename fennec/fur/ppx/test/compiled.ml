(* A file of web/ as the ppx leaves it for one of the two sides. *)

open Ppxlib

type kind = Method | Handler

let side ~browser kind path text =
  let open Fennec_fur_ppx.Fur_ppx in
  methods := kind = Method;
  handlers := kind = Handler;
  for_the_browser := browser;
  let source = Lexing.from_string text in
  Lexing.set_filename source path;
  match Pprintast.string_of_structure (Driver.map_structure (Parse.implementation source)) with
  | text -> text
  | exception exn -> ( match Location.Error.of_exn exn with Some e -> "Error: " ^ Location.Error.message e | None -> raise exn)

let in_the_browser = side ~browser:true
let on_the_server = side ~browser:false
let contains = Hunt_unit.contains
let is_refused text = List.exists (fun prefix -> String.starts_with ~prefix text) [ "Error: fennec: "; "Error: fur: " ]
