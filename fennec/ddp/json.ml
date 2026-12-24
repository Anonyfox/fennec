(* A tiny, pure JSON value + parser + serializer. Pure OCaml string processing, so the WHOLE DDP
   protocol layer (EJSON codec, message codec) is shared between native and JavaScript with no
   Yojson/Js.Json target split. UTF-8 is passed through verbatim on output (only the quote,
   backslash and control chars are escaped); backslash-u escapes on input are decoded to UTF-8
   (including surrogate pairs). What is no UTF-8 neither comes in nor goes out. Numbers round-trip as integers when integral. Sized for protocol
   frames. *)

type t =
  | Null
  | Bool of bool
  | Number of float
  | String of string
  | List of t list
  | Obj of (string * t) list

(* ---- serialize ----------------------------------------------------------- *)

let escaped = function
  | '"' -> "\\\""
  | '\\' -> "\\\\"
  | '\n' -> "\\n"
  | '\r' -> "\\r"
  | '\t' -> "\\t"
  | '\b' -> "\\b"
  | '\012' -> "\\f"
  | c -> Printf.sprintf "\\u%04x" (Char.code c)

(* What needs no escape goes in runs. JSON is UTF-8, and a browser hangs up on a frame that is not: for bytes that are no letter
   (an app that has cut a text in the middle of one, say) stands U+FFFD, as wherever a browser reads them. *)
let write_string (buf : Buffer.t) (s : string) =
  let rec run start i =
    if i = String.length s then Buffer.add_substring buf s start (i - start)
    else
      match String.unsafe_get s i with
      | ('"' | '\\' | '\000' .. '\031') as c -> instead start i (escaped c) (i + 1)
      | '\032' .. '\127' -> run start (i + 1)
      | _ ->
          let letter = String.get_utf_8_uchar s i in
          let next = i + Uchar.utf_decode_length letter in
          if Uchar.utf_decode_is_valid letter then run start next else instead start i "\xef\xbf\xbd" next
  and instead start i text next =
    Buffer.add_substring buf s start (i - start);
    Buffer.add_string buf text;
    run next next
  in
  Buffer.add_char buf '"';
  run 0 0;
  Buffer.add_char buf '"'

(* the integral cutoff shared by serialize and (in Ejson) the Int/Float decode boundary *)
let int_cutoff = 1e15

external format : string -> float -> string = "caml_format_float"

let number_to_string (f : float) : string =
  (* JSON has no NaN/Infinity; match JSON.stringify and emit null rather than invalid wire bytes *)
  if not (Float.is_finite f) then "null"
  else if Float.is_integer f && Float.abs f < int_cutoff then string_of_int (int_of_float f)
  else
    (* 0.1 is 0.10000000000000001 with all digits that a double can need, and almost no number needs them *)
    let short = format "%.15g" f in
    if float_of_string short = f then short else format "%.17g" f

let write_all buf write_one = List.iteri (fun i one -> if i > 0 then Buffer.add_char buf ','; write_one one)

let write_list buf write xs =
  Buffer.add_char buf '[';
  write_all buf (write buf) xs;
  Buffer.add_char buf ']'

let write_object buf write fields =
  Buffer.add_char buf '{';
  write_all buf (fun (name, value) -> write_string buf name; Buffer.add_char buf ':'; write buf value) fields;
  Buffer.add_char buf '}'

let rec write (buf : Buffer.t) (j : t) =
  match j with
  | Null -> Buffer.add_string buf "null"
  | Bool b -> Buffer.add_string buf (string_of_bool b)
  | Number f -> Buffer.add_string buf (number_to_string f)
  | String s -> write_string buf s
  | List xs -> write_list buf write xs
  | Obj kvs -> write_object buf write kvs

let text writer =
  let buf = Buffer.create 256 in
  writer buf;
  Buffer.contents buf

let to_string (j : t) : string = text (fun buf -> write buf j)

(* ---- parse --------------------------------------------------------------- *)

exception Parse_error of string

let parse (s : string) : t =
  let n = String.length s in
  let pos = ref 0 in
  let depth = ref 0 in
  let fail msg = raise (Parse_error (Printf.sprintf "%s at %d" msg !pos)) in
  let peek () = if !pos < n then s.[!pos] else '\000' in
  let adv () = incr pos in
  let rec skip_ws () =
    if !pos < n then
      match s.[!pos] with ' ' | '\t' | '\n' | '\r' -> adv (); skip_ws () | _ -> ()
  in
  let expect c = if peek () = c then adv () else fail (Printf.sprintf "expected %c" c) in
  (* encode a Unicode code point as UTF-8 into buf *)
  let add_utf8 buf cp =
    if cp < 0x80 then Buffer.add_char buf (Char.chr cp)
    else if cp < 0x800 then (
      Buffer.add_char buf (Char.chr (0xC0 lor (cp lsr 6)));
      Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3F))))
    else if cp < 0x10000 then (
      Buffer.add_char buf (Char.chr (0xE0 lor (cp lsr 12)));
      Buffer.add_char buf (Char.chr (0x80 lor ((cp lsr 6) land 0x3F)));
      Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3F))))
    else (
      Buffer.add_char buf (Char.chr (0xF0 lor (cp lsr 18)));
      Buffer.add_char buf (Char.chr (0x80 lor ((cp lsr 12) land 0x3F)));
      Buffer.add_char buf (Char.chr (0x80 lor ((cp lsr 6) land 0x3F)));
      Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3F))))
  in
  let hex4 () =
    let v = ref 0 in
    for _ = 1 to 4 do
      let c = peek () in
      let d =
        match c with
        | '0' .. '9' -> Char.code c - Char.code '0'
        | 'a' .. 'f' -> Char.code c - Char.code 'a' + 10
        | 'A' .. 'F' -> Char.code c - Char.code 'A' + 10
        | _ -> fail "bad \\u escape"
      in
      v := (!v * 16) + d;
      adv ()
    done;
    !v
  in
  let parse_string () =
    expect '"';
    let buf = Buffer.create 32 in
    let rec loop () =
      if !pos >= n then fail "unterminated string";
      let c = s.[!pos] in
      adv ();
      match c with
      | '"' -> ()
      | '\\' -> (
          let e = peek () in
          adv ();
          match e with
          | '"' -> Buffer.add_char buf '"'; loop ()
          | '\\' -> Buffer.add_char buf '\\'; loop ()
          | '/' -> Buffer.add_char buf '/'; loop ()
          | 'n' -> Buffer.add_char buf '\n'; loop ()
          | 'r' -> Buffer.add_char buf '\r'; loop ()
          | 't' -> Buffer.add_char buf '\t'; loop ()
          | 'b' -> Buffer.add_char buf '\b'; loop ()
          | 'f' -> Buffer.add_char buf '\012'; loop ()
          | 'u' ->
              let cp = hex4 () in
              let cp =
                if cp >= 0xD800 && cp <= 0xDBFF then (
                  (* high surrogate; expect a \uXXXX low surrogate, else the replacement char *)
                  if peek () = '\\' then (
                    adv ();
                    if peek () = 'u' then (
                      adv ();
                      let lo = hex4 () in
                      if lo >= 0xDC00 && lo <= 0xDFFF then
                        0x10000 + ((cp - 0xD800) lsl 10) + (lo - 0xDC00)
                      else 0xFFFD)
                    else 0xFFFD)
                  else 0xFFFD)
                else if cp >= 0xDC00 && cp <= 0xDFFF then 0xFFFD (* lone low surrogate *)
                else cp
              in
              add_utf8 buf cp;
              loop ()
          | _ -> fail "bad escape")
      | '\128' .. '\255' ->
          let letter = String.get_utf_8_uchar s (!pos - 1) in
          if not (Uchar.utf_decode_is_valid letter) then fail "no UTF-8";
          Buffer.add_utf_8_uchar buf (Uchar.utf_decode_uchar letter);
          pos := !pos - 1 + Uchar.utf_decode_length letter;
          loop ()
      | c -> Buffer.add_char buf c; loop ()
    in
    loop ();
    Buffer.contents buf
  in
  let rec parse_value () =
    skip_ws ();
    match peek () with
    | '"' -> String (parse_string ())
    | '{' -> incr depth; if !depth > 1000 then fail "nesting too deep"; let v = parse_obj () in decr depth; v
    | '[' -> incr depth; if !depth > 1000 then fail "nesting too deep"; let v = parse_arr () in decr depth; v
    | 't' -> lit "true" (Bool true)
    | 'f' -> lit "false" (Bool false)
    | 'n' -> lit "null" Null
    | c when c = '-' || (c >= '0' && c <= '9') -> parse_number ()
    | _ -> fail "unexpected character"
  and lit word v =
    let len = String.length word in
    if !pos + len <= n && String.sub s !pos len = word then (pos := !pos + len; v)
    else fail ("expected " ^ word)
  and parse_number () =
    let start = !pos in
    if peek () = '-' then adv ();
    while (match peek () with '0' .. '9' -> true | _ -> false) do adv () done;
    if peek () = '.' then (
      adv ();
      while (match peek () with '0' .. '9' -> true | _ -> false) do adv () done);
    (match peek () with
    | 'e' | 'E' ->
        adv ();
        (match peek () with '+' | '-' -> adv () | _ -> ());
        while (match peek () with '0' .. '9' -> true | _ -> false) do adv () done
    | _ -> ());
    (match float_of_string_opt (String.sub s start (!pos - start)) with
     | Some f -> Number f
     | None -> fail "invalid number")
  and parse_arr () =
    expect '[';
    skip_ws ();
    if peek () = ']' then (adv (); List [])
    else (
      let acc = ref [] in
      let rec loop () =
        let v = parse_value () in
        acc := v :: !acc;
        skip_ws ();
        match peek () with
        | ',' -> adv (); loop ()
        | ']' -> adv ()
        | _ -> fail "expected , or ]"
      in
      loop ();
      List (List.rev !acc))
  and parse_obj () =
    expect '{';
    skip_ws ();
    if peek () = '}' then (adv (); Obj [])
    else (
      let acc = ref [] in
      let rec loop () =
        skip_ws ();
        let k = parse_string () in
        skip_ws ();
        expect ':';
        let v = parse_value () in
        acc := (k, v) :: !acc;
        skip_ws ();
        match peek () with
        | ',' -> adv (); loop ()
        | '}' -> adv ()
        | _ -> fail "expected , or }"
      in
      loop ();
      Obj (List.rev !acc))
  in
  let v = parse_value () in
  skip_ws ();
  if !pos <> n then fail "trailing characters";
  v

(* ---- small accessors used by the codecs ---------------------------------- *)

(* a non-raising parse for the network boundary, where malformed input is expected *)
let parse_opt (s : string) : t option = try Some (parse s) with Parse_error _ -> None

let member (k : string) (j : t) : t option =
  match j with Obj kvs -> List.assoc_opt k kvs | _ -> None

let to_string_opt = function String s -> Some s | _ -> None
let to_list_opt = function List xs -> Some xs | _ -> None
