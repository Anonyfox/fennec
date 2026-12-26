include Burrow_core.Json

let parse text = if String.is_valid_utf_8 text then parse text else raise (Parse_error "a text that is no UTF-8")

let%prop "a number has as many digits as it needs, and comes back as it was" =
  Hunt_prop.forall ~print:string_of_float Hunt_prop.Gen.(oneof [ float; map (fun n -> float_of_int n /. 100.) (int_bound 10_000_000) ]) (fun f ->
      match parse (to_string (Number f)) with Number back -> back = f | _ -> not (Float.is_finite f))

let parse_opt text = match parse text with json -> Some json | exception Parse_error _ -> None

let%test "what comes in is UTF-8, or no message" =
  parse_opt "\"Gr\xc3\xbc\xc3\x9fe\"" = Some (String "Grüße")
  && parse_opt "\"a\xffb\"" = None && parse_opt "\"a\xc3" = None && parse_opt "\"a\xc3\"" = None

let%test "JSON rejects trailing garbage and a lone minus" =
  (match parse_opt "1 xyz" with None -> true | Some _ -> false)
  && (match parse_opt "-" with None -> true | Some _ -> false)
  && (match parse_opt "[1,2]" with Some (List _) -> true | _ -> false)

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

(* A browser hangs up on a frame that is no UTF-8, and asks again: one such text in a collection would shut out whoever subscribes. *)
let%test "what goes out is UTF-8: U+FFFD stands for bytes that are no letter" =
  let written s = to_string (String s) in
  written "Gr\xc3\xbc\xc3\x9fe, \"\xf0\x9f\xa6\x8a\"\n" = "\"Grüße, \\\"🦊\\\"\\n\""
  && written "a\xffb" = "\"a\u{FFFD}b\""
  && written (String.sub "Grü" 0 3) = "\"Gr\u{FFFD}\""
  && written "\xff\001" = "\"\u{FFFD}\\u0001\"" && written "" = "\"\""

let%test "JSON serializes non-finite numbers as null (valid wire bytes)" =
  to_string (Number (1.0 /. 0.0)) = "null" && to_string (Number nan) = "null"
