type t = { name : string option; email : string }

let v ?name email =
  let name = match name with Some n when String.trim n <> "" -> Some (String.trim n) | _ -> None in
  { name; email = String.trim email }

let of_string s =
  let s = String.trim s in
  match String.rindex_opt s '<' with
  | Some i -> (
    match String.index_from_opt s i '>' with
    | Some j ->
      let email = String.trim (String.sub s (i + 1) (j - i - 1)) in
      let name = String.trim (String.sub s 0 i) in
      v ?name:(if name = "" then None else Some name) email
    | None -> v s)
  | None -> v s

let email t = t.email

(* Nothing in it means something to a mail server or in a header, so it can only be one address. Letters of other alphabets are
   for the server to take or not. *)
let valid t =
  let word ?(also = "") text =
    text <> "" && String.for_all (fun c -> c > ' ' && c <> '\x7f' && (String.contains also c || not (String.contains "()<>[]:;,\\\"" c))) text
  in
  match String.split_on_char '@' t.email with
  | [ who; place ] -> word who && (word place || (String.starts_with ~prefix:"[" place && word ~also:"[]:" place))
  | _ -> false

(* RFC 5322 "specials" — their presence in a display-name phrase forces a quoted-string *)
let has_specials s = String.exists (fun c -> String.contains "()<>[]:;@\\,.\"" c) s

(* a quoted-string: wrap in DQUOTE, backslash-escaping DQUOTE and backslash *)
let quote s =
  let b = Buffer.create (String.length s + 2) in
  Buffer.add_char b '"';
  String.iter (fun c -> if c = '"' || c = '\\' then Buffer.add_char b '\\'; Buffer.add_char b c) s;
  Buffer.add_char b '"';
  Buffer.contents b

let encode_name name =
  let name = Mail_words.line name in
  if has_specials name && Mail_words.plain name then quote name else Mail_words.text name

let to_string t =
  match t.name with
  | None -> t.email
  | Some name -> (if has_specials name then quote name else name) ^ " <" ^ t.email ^ ">"

let to_header t =
  let email = Mail_words.line t.email in
  match t.name with None -> email | Some n -> encode_name n ^ " <" ^ email ^ ">"

(* each on a line of its own, for a line has room for thirty or so *)
let header_list addrs = String.concat ",\r\n " (List.map to_header addrs)

(* ---- inline tests ---- *)

let%test "bare address has no name and round-trips through the envelope" =
  let a = v "ada@example.com" in
  a.name = None && email a = "ada@example.com" && to_header a = "ada@example.com"

let%test "named address renders as a 5322 phrase" =
  to_header (v ~name:"Ada Lovelace" "ada@example.com") = "Ada Lovelace <ada@example.com>"

let%test "a name with specials is quoted; a non-ASCII name is RFC-2047 encoded" =
  to_header (v ~name:"Lovelace, Ada" "ada@x.com") = "\"Lovelace, Ada\" <ada@x.com>"
  && to_header (v ~name:"Adèle" "a@x.com") = "=?UTF-8?B?" ^ Base64.encode_string "Adèle" ^ "?= <a@x.com>"

let%test "as somebody reads it, a name has its own letters" =
  List.map to_string [ v "ada@x.com"; v ~name:"Jörg Bär" "joerg@x.com"; v ~name:"Bär, Jörg" "joerg@x.com" ]
  = [ "ada@x.com"; "Jörg Bär <joerg@x.com>"; "\"Bär, Jörg\" <joerg@x.com>" ]

let%test "of_string parses both forms and ignores surrounding space" =
  let a = of_string "  Ada <ada@example.com> " and b = of_string "bob@example.com" in
  a.name = Some "Ada" && a.email = "ada@example.com" && b.name = None && b.email = "bob@example.com"

let%test_unit "what is an address" =
  let is expected email = Hunt_unit.check (Printf.sprintf "%S" email) (valid (v email) = expected) in
  List.iter (is true) [ "ada@example.com"; " ada@example.com "; "a.b+c'd@x-y.example"; "root@localhost"; "ada@[10.0.0.1]"; "ada@[IPv6:::1]"; "jörg@bär.example" ];
  List.iter (is false)
    [ ""; "ada"; "@example.com"; "ada@"; "ada@b@example.com"; "ada lovelace@example.com"; "ada@example.com, bob@example.com"; "a@example.com,b";
      "ada@example.com>\r\nRCPT TO:<bob@example.com"; "<ada@example.com>"; "ada\x00@example.com"; "group:ada@example.com" ]
