include Burrow_core.Json

let parse text = if String.is_valid_utf_8 text then parse text else raise (Parse_error "a text that is no UTF-8")
let parse_opt text = match parse text with json -> Some json | exception Parse_error _ -> None
let write_string = write_text

(* JSON, element by element, for who has something else than a [t] *)
let write_all buf write_one = List.iteri (fun i one -> if i > 0 then Buffer.add_char buf ','; write_one one)

let write_list buf write xs =
  Buffer.add_char buf '[';
  write_all buf (write buf) xs;
  Buffer.add_char buf ']'

let write_object buf write fields =
  Buffer.add_char buf '{';
  write_all buf (fun (name, value) -> write_string buf name; Buffer.add_char buf ':'; write buf value) fields;
  Buffer.add_char buf '}'

let text writer =
  let buf = Buffer.create 256 in
  writer buf;
  Buffer.contents buf
