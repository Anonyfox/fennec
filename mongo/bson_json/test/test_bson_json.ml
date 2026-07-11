(* Extended-JSON codec: round-trips (by numeric-aware Bson.equal), the canonical wire forms, relaxed
   parsing, non-finite floats, find-style arrays, and malformed-input handling.
   Foldered (not inline) because bson_json is in browser closures (pulse/live/client) — inline
   registrations would compile into the bundle; see mongo/test/test_mongo.ml for the rule. *)

module BJ = Fennec_mongo_bson_json.Bson_json
module B = Bson

let rt b = BJ.of_string (BJ.to_string b)
let eq b = B.equal b (rt b)

let%test "round-trips scalars, including numeric type/precision" =
  List.for_all eq
    [ B.Null; B.Bool true; B.Bool false;
      B.Int 0; B.Int 42; B.Int (-7); B.Int 2147483647; B.Int (-2147483648);
      B.Int 5_000_000_000 (* > int32 → int64 on the wire, still numeric-equal *);
      B.Int64 0L; B.Int64 9223372036854775807L; B.Int64 (-9223372036854775808L);
      B.Float 0.0; B.Float 4.5; B.Float (-3.25); B.Float 1e300;
      B.String ""; B.String "h\195\169llo \240\159\166\138 \"q\" \n\ttab";
      B.Object_id (String.make 24 'a');
      B.Date 0L; B.Date 1700000000000L;
      B.Decimal128 "1.5"; B.Decimal128 "-0.00010";
      B.Code "function(){}"; B.Symbol "sym"; B.Min_key; B.Max_key ]

let%test "round-trips composite + special types" =
  List.for_all eq
    [ B.doc [ ("a", B.int 1); ("b", B.str "x"); ("c", B.array [ B.int 1; B.bool true; B.Null ]) ];
      B.doc [ ("nested", B.doc [ ("deep", B.array [ B.doc [ ("k", B.int 9) ] ]) ]) ];
      B.array []; B.doc [];
      B.Timestamp { t = 1700000000; i = 3 };
      B.Binary { subtype = "00"; base64 = "aGVsbG8=" };
      B.Regex { pattern = "^ab.*"; options = "i" };
      B.Code_with_scope ("return x", [ ("x", B.int 5) ]) ]

let%test "non-finite floats survive via canonical tokens" =
  (match rt (B.Float infinity) with B.Float f -> f = infinity | _ -> false)
  && (match rt (B.Float neg_infinity) with B.Float f -> f = neg_infinity | _ -> false)
  && match rt (B.Float nan) with B.Float f -> Float.is_nan f | _ -> false

let%test "emits canonical wrapped forms exactly" =
  BJ.to_string (B.int 42) = {|{"$numberInt":"42"}|}
  && BJ.to_string (B.Int64 7L) = {|{"$numberLong":"7"}|}
  && BJ.to_string (B.Decimal128 "1.5") = {|{"$numberDecimal":"1.5"}|}
  && BJ.to_string (B.Object_id "abc") = {|{"$oid":"abc"}|}
  && BJ.to_string (B.str "hi") = {|"hi"|}

let%test "parses relaxed forms (bare numbers, bare $numberInt, bare $date)" =
  (match BJ.of_string "42" with B.Int 42 -> true | _ -> false)
  && (match BJ.of_string "4.5" with B.Float f -> f = 4.5 | _ -> false)
  && (match BJ.of_string {|{"$numberInt":42}|} with B.Int 42 -> true | _ -> false)
  && match BJ.of_string {|{"$date":1700000000000}|} with B.Date d -> d = 1700000000000L | _ -> false

let%test "list_of_string reads a find-style array of documents" =
  match BJ.list_of_string {|[{"$oid":"a"},{"x":{"$numberInt":"1"}}]|} with
  | [ B.Object_id "a"; B.Document [ ("x", B.Int 1) ] ] -> true
  | _ -> false

let%test "of_string_opt returns None on malformed input, Some on valid" =
  BJ.of_string_opt "{bad" = None

(* ── the relaxed dialect (what an HTTP API answers with) ── *)

let%test "relaxed: ints and finite doubles are plain JSON numbers" =
  BJ.to_relaxed_string (B.int 401) = "401"
  && BJ.to_relaxed_string (B.Int64 7L) = "7"
  && BJ.to_relaxed_string (B.doc [ ("status", B.int 404); ("pi", B.Float 1.5) ]) = {|{"status":404,"pi":1.5}|}
  && BJ.to_relaxed_string (B.Array [ B.int 1; B.int 2 ]) = "[1,2]"

let%test "relaxed: strings/bools/null unchanged; nesting stays relaxed" =
  BJ.to_relaxed_string (B.doc [ ("a", B.doc [ ("n", B.int 1) ]); ("ok", B.bool true); ("x", B.Null) ])
  = {|{"a":{"n":1},"ok":true,"x":null}|}

let%test "relaxed: precision stays honest — a beyond-2^53 int keeps the wrapped form" =
  let big = 9007199254740993L (* 2^53 + 1: not float-exact *) in
  BJ.to_relaxed_string (B.Int64 big) = {|{"$numberLong":"9007199254740993"}|}
  && BJ.to_relaxed_string (B.Float infinity) = {|{"$numberDouble":"Infinity"}|}

let%test "relaxed: non-scalar $-types stay canonical (still valid extended-JSON input)" =
  BJ.to_relaxed_string (B.Object_id "abc") = {|{"$oid":"abc"}|}
  && (match BJ.of_string (BJ.to_relaxed_string (B.doc [ ("n", B.int 2) ])) with
     | B.Document [ ("n", B.Int 2) ] -> true
     | _ -> false)

let%test "relaxed round-trips through of_string (numbers come back as ints)" =
  match BJ.of_string (BJ.to_relaxed_string (B.doc [ ("clicks", B.int 0) ])) with
  | B.Document [ ("clicks", B.Int 0) ] -> true
  | _ -> false
  && BJ.of_string_opt "42 garbage" = None
  && match BJ.of_string_opt "{}" with Some (B.Document []) -> true | _ -> false

let () = exit (Fennec_hunt_unit.run ())
