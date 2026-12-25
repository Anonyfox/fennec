open Fur.Url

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
