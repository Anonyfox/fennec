(* URLs built and read the same way on the server and in the browser: no JS. *)

let encode = Paw_path.encode

(* a query string is a text: for bytes that are no letter stands U+FFFD, as with a browser's own URLSearchParams *)
let decode s = Paw_path.(utf_8 (decode ~plus:' ' s))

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
