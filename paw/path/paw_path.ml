(* See paw_path.mli. *)

let hex = function '0' .. '9' as c -> Char.code c - 48 | 'a' .. 'f' as c -> Char.code c - 87 | 'A' .. 'F' as c -> Char.code c - 55 | _ -> -1

let decode ?(plus = '+') s =
  if not (String.contains s '%' || (plus <> '+' && String.contains s '+')) then s
  else begin
    let n = String.length s in
    let b = Buffer.create n in
    let rec from i =
      if i < n then
        match s.[i] with
        | '%' when i + 2 < n && hex s.[i + 1] >= 0 && hex s.[i + 2] >= 0 ->
          Buffer.add_char b (Char.chr ((hex s.[i + 1] * 16) + hex s.[i + 2]));
          from (i + 3)
        | '+' -> Buffer.add_char b plus; from (i + 1)
        | c -> Buffer.add_char b c; from (i + 1)
    in
    from 0;
    Buffer.contents b
  end

let escape b c = Buffer.add_string b (Printf.sprintf "%%%02X" (Char.code c))

let encode s =
  let b = Buffer.create (String.length s + 8) in
  String.iter (function ('A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '-' | '.' | '_' | '~') as c -> Buffer.add_char b c | c -> escape b c) s;
  Buffer.contents b

(* WHATWG's decoding, which a browser does wherever it reads a text *)
let utf_8 s =
  if String.is_valid_utf_8 s then s
  else begin
    let b = Buffer.create (String.length s + 8) in
    let rec from i =
      if i < String.length s then begin
        let letter = String.get_utf_8_uchar s i in
        Buffer.add_utf_8_uchar b (Uchar.utf_decode_uchar letter);
        from (i + Uchar.utf_decode_length letter)
      end
    in
    from 0;
    Buffer.contents b
  end

(* what can stand in a path as it is: RFC 3986's pchar without its escapes *)
let stands = function
  | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '-' | '.' | '_' | '~' | '!' | '$' | '&' | '\'' | '(' | ')' | '*' | '+' | ',' | ';' | '=' | ':' | '@' -> true
  | _ -> false

(* Nearly every path that comes in is plain, and each request asks: one look at each byte, and nothing is allocated. *)
let is_plain path =
  let n = String.length path in
  let is_name began until =
    match until - began with
    | 0 -> false
    | 1 -> path.[began] <> '.'
    | 2 -> not (path.[began] = '.' && path.[began + 1] = '.')
    | _ -> true
  in
  let rec from began i =
    if i = n then is_name began i
    else if path.[i] = '/' then is_name began i && from (i + 1) (i + 1)
    else stands path.[i] && from began (i + 1)
  in
  n > 0 && path.[0] = '/' && (n = 1 || from 1 1)

let written = function
  | [] -> "/"
  | names ->
    let b = Buffer.create 64 in
    List.iter (fun name -> Buffer.add_char b '/'; String.iter (fun c -> if stands c then Buffer.add_char b c else escape b c) name) names;
    Buffer.contents b

let plain path =
  if is_plain path then path
  else
    let step above name =
      match decode name with
      | "" | "." -> above
      | ".." -> ( match above with [] -> [] | _ :: rest -> rest)
      | name -> name :: above
    in
    written (List.rev (List.fold_left step [] (String.split_on_char '/' path)))

let split path = List.filter (fun name -> name <> "") (String.split_on_char '/' path)
let names path = List.map decode (split path)
let is_name = function "" | "." | ".." -> false | _ -> true
let of_names names = written (List.filter is_name names)

let address s =
  let stands = function '"' | '<' | '>' | '\\' | '^' | '`' | '{' | '|' | '}' -> false | '!' .. '~' -> true | _ -> false in
  if String.for_all stands s then s
  else begin
    let b = Buffer.create (String.length s + 16) in
    String.iter (fun c -> if stands c then Buffer.add_char b c else escape b c) s;
    Buffer.contents b
  end

let covers above path =
  let n = String.length above in
  n <= 1 || (String.starts_with ~prefix:above path && (String.length path = n || path.[n] = '/'))
