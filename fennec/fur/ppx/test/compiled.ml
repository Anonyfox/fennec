(* A file of web/ as the ppx leaves it for one of the two sides. *)

open Ppxlib

type kind = Method | Handler | Component

let side ~browser kind path text =
  let open Fennec_fur_ppx.Fur_ppx in
  method_mode := kind = Method;
  handler_mode := kind = Handler;
  conn_client := browser && kind = Handler;
  data_client := browser && kind <> Handler;
  let source = Lexing.from_string text in
  Lexing.set_filename source path;
  match Pprintast.string_of_structure (Driver.map_structure (Parse.implementation source)) with
  | text -> text
  | exception exn -> ( match Location.Error.of_exn exn with Some e -> "Error: " ^ Location.Error.message e | None -> raise exn)

let in_the_browser = side ~browser:true
let on_the_server = side ~browser:false
let contains = Hunt_unit.contains
let is_refused text = String.starts_with ~prefix:"Error: fennec: " text
