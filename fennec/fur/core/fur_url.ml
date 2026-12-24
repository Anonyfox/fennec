(* URLs built and read the same way on the server and in the browser: no Paw (server-only), no JS. *)

let encode s =
  let b = Buffer.create (String.length s + 8) in
  String.iter
    (fun c ->
      match c with
      | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '-' | '_' | '.' | '~' -> Buffer.add_char b c
      | c -> Buffer.add_string b (Printf.sprintf "%%%02X" (Char.code c)))
    s;
  Buffer.contents b

let hex c =
  match c with
  | '0' .. '9' -> Some (Char.code c - 48)
  | 'a' .. 'f' -> Some (Char.code c - 87)
  | 'A' .. 'F' -> Some (Char.code c - 55)
  | _ -> None

(* a query string is a text: for bytes that are no letter stands U+FFFD, as with a browser's own URLSearchParams *)
let utf_8 s =
  if String.is_valid_utf_8 s then s
  else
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

let decode s =
  if not (String.contains s '%' || String.contains s '+') then s
  else
    let b = Buffer.create (String.length s) and n = String.length s in
    let rec go i =
      if i < n then
        match s.[i] with
        | '+' -> Buffer.add_char b ' '; go (i + 1)
        | '%' when i + 2 < n -> (
          match (hex s.[i + 1], hex s.[i + 2]) with
          | Some h, Some l -> Buffer.add_char b (Char.chr ((h * 16) + l)); go (i + 3)
          | _ -> Buffer.add_char b '%'; go (i + 1))
        | c -> Buffer.add_char b c; go (i + 1)
    in
    go 0;
    utf_8 (Buffer.contents b)

let query pairs =
  List.filter_map (fun (k, v) -> if v = "" then None else Some (encode k ^ "=" ^ encode v)) pairs |> String.concat "&"

let with_query path pairs = match query pairs with "" -> path | q -> path ^ "?" ^ q

let parse q =
  String.split_on_char '&' q
  |> List.filter_map (fun kv ->
         if kv = "" then None
         else
           match String.index_opt kv '=' with
           | None -> Some (decode kv, "")
           | Some i -> Some (decode (String.sub kv 0 i), decode (String.sub kv (i + 1) (String.length kv - i - 1))))

let%test "encode keeps only the unreserved characters; decode reads it back, + as a space" =
  encode "a b/c&d=é~" = "a%20b%2Fc%26d%3D%C3%A9~" && decode (encode "a b/c&d=é~") = "a b/c&d=é~"
  && decode "two+words" = "two words" && decode "plain" = "plain" && decode "a%FFb" = "a\u{FFFD}b"

let%test "a query leaves out what is unset; with_query adds the ? only when there is one" =
  query [ ("q", "salt flats"); ("region", ""); ("page", "2") ] = "q=salt%20flats&page=2"
  && with_query "/search" [ ("q", "") ] = "/search" && with_query "/search" [ ("q", "a&b") ] = "/search?q=a%26b"

let%test "parse decodes like a form: a bare key is \"\", a malformed escape stays literal" =
  parse "slow=1&q=two+words&x=a%20b%2Fc&flag&bad=%zz&tail=%4"
  = [ ("slow", "1"); ("q", "two words"); ("x", "a b/c"); ("flag", ""); ("bad", "%zz"); ("tail", "%4") ]
  && parse "" = [] && parse (query [ ("k", "v w") ]) = [ ("k", "v w") ]
