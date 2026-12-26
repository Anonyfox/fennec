(* EJSON wire codec: Bson.t (the in-memory value) <-> Json.t (the on-the-wire JSON projection).
   Implements the DDP/EJSON spec's four escape objects:

     Date         {"$date": <ms since epoch>}
     Binary       {"$binary": "<base64>"}
     custom type  {"$type": "<name>", "$value": <ejson>}     (ObjectID is "oid")
     escape       {"$escape": <obj>}   (a literal object shaped like a marker)

   Numbers are JS doubles on the wire; decode picks Int when integral. Escaping is minimal and
   shape-exact — we wrap only an object that would otherwise be misread as a marker — matching
   Meteor so data round-trips both ways. *)

(* a JSON object that structurally matches one of the EJSON markers, hence would be
   misinterpreted on decode unless escaped *)
let looks_like_marker (j : Json.t) : bool =
  match j with
  | Json.Obj [ ("$date", Json.Number _) ] -> true
  | Json.Obj [ ("$binary", Json.String _) ] -> true
  | Json.Obj [ ("$escape", _) ] -> true
  (* both key orders, since decode accepts both — otherwise a literal {$value;$type} document is
     not escaped on encode and is then misread as a custom type on decode (silent corruption) *)
  | Json.Obj [ ("$type", Json.String _); ("$value", _) ] -> true
  | Json.Obj [ ("$value", _); ("$type", Json.String _) ] -> true
  | _ -> false

(* a half of a timestamp has 32 bits without a sign, and an [int] of a browser 32 with one *)
let of_half n = Json.Number (if n < 0 then float_of_int n +. 4294967296. else float_of_int n)
let half f = Int64.to_int (Int64.of_float f)

let rec of_bson (b : Bson.t) : Json.t =
  match b with
  | Bson.Null -> Json.Null
  | Bson.Bool x -> Json.Bool x
  | Bson.Int n -> Json.Number (float_of_int n)
  | Bson.Int64 n ->
      (* Int64: preserve type + full 64-bit magnitude via a string $value (a bare JS double loses
         both beyond 2^53). The $type/$value shape is already escape-safe via [looks_like_marker]. *)
      Json.Obj [ ("$type", Json.String "Int64"); ("$value", Json.String (Int64.to_string n)) ]
  | Bson.Float f -> Json.Number f
  | Bson.String s -> Json.String s
  | Bson.Array xs -> Json.List (List.map of_bson xs)
  | Bson.Document kvs -> of_doc kvs
  | Bson.Object_id hex -> Json.Obj [ ("$type", Json.String "oid"); ("$value", Json.String hex) ]
  | Bson.Date ms -> Json.Obj [ ("$date", Json.Number (Int64.to_float ms)) ]
  | Bson.Binary { data; _ } -> Json.Obj [ ("$binary", Json.String (Burrow_core.Base64.encode data)) ]
  | Bson.Decimal128 s -> Json.Obj [ ("$type", Json.String "Decimal"); ("$value", Json.String s) ]
  | Bson.Regex { pattern; options } ->
      Json.Obj
        [ ("$type", Json.String "Regex");
          ("$value", Json.List [ Json.String pattern; Json.String options ]) ]
  | Bson.Code s -> Json.Obj [ ("$type", Json.String "Code"); ("$value", Json.String s) ]
  | Bson.Code_with_scope (s, kvs) ->
      Json.Obj
        [ ("$type", Json.String "CodeScope");
          ("$value", Json.List [ Json.String s; of_doc kvs ]) ]
  | Bson.Timestamp { t; i } ->
      Json.Obj
        [ ("$type", Json.String "Timestamp");
          ("$value", Json.List [ of_half t; of_half i ]) ]
  | Bson.Symbol s -> Json.String s
  | Bson.Min_key -> Json.Obj [ ("$type", Json.String "MinKey"); ("$value", Json.Number 0.) ]
  | Bson.Max_key -> Json.Obj [ ("$type", Json.String "MaxKey"); ("$value", Json.Number 0.) ]

and of_doc kvs =
  let inner = Json.Obj (List.map (fun (k, v) -> (k, of_bson v)) kvs) in
  if looks_like_marker inner then Json.Obj [ ("$escape", inner) ] else inner

let rec to_bson (j : Json.t) : Bson.t =
  match j with
  | Json.Null -> Bson.Null
  | Json.Bool b -> Bson.Bool b
  | Json.Number f -> Json.bson_of_number f
  | Json.String s -> Bson.String s
  | Json.List xs -> Bson.Array (List.map to_bson xs)
  | Json.Obj kvs -> of_obj kvs

and of_obj kvs =
  match kvs with
  | [ ("$date", Json.Number ms) ] when Float.is_finite ms -> Bson.Date (Int64.of_float ms)
  | [ ("$binary", Json.String text) ] -> (
    match Burrow_core.Base64.decode text with
    | Some data -> Bson.Binary { subtype = 0; data }
    | None -> Bson.Document [ ("$binary", Bson.String text) ])
  | [ ("$escape", Json.Obj inner) ] ->
      (* the object is literal: decode its values but do NOT treat it as a marker *)
      Bson.Document (List.map (fun (k, v) -> (k, to_bson v)) inner)
  | [ ("$escape", other) ] -> to_bson other
  | [ ("$type", Json.String ty); ("$value", v) ]
  | [ ("$value", v); ("$type", Json.String ty) ] -> of_typed ty v
  | _ -> Bson.Document (List.map (fun (k, v) -> (k, to_bson v)) kvs)

and of_typed ty v =
  match (ty, v) with
  | "oid", Json.String hex -> Bson.Object_id hex
  | "Decimal", Json.String s -> Bson.Decimal128 s
  | "Int64", Json.String s -> ( match Int64.of_string_opt s with Some n -> Bson.Int64 n | None -> Bson.Null )
  | "Code", Json.String s -> Bson.Code s
  | "Regex", Json.List [ Json.String p; Json.String o ] ->
      Bson.Regex { pattern = p; options = o }
  | "CodeScope", Json.List [ Json.String s; Json.Obj kvs ] ->
      Bson.Code_with_scope (s, List.map (fun (k, x) -> (k, to_bson x)) kvs)
  | "Timestamp", Json.List [ Json.Number t; Json.Number i ]
    when Float.is_finite t && Float.is_finite i ->
      Bson.Timestamp { t = half t; i = half i }
  | "MinKey", _ -> Bson.Min_key
  | "MaxKey", _ -> Bson.Max_key
  | _ -> Bson.Document [ ("$type", Bson.String ty); ("$value", to_bson v) ]

(* convenience: a document <-> a JSON object (fields are always documents) *)
let doc_to_json (kvs : (string * Bson.t) list) : Json.t = of_doc kvs

let json_to_doc (j : Json.t) : (string * Bson.t) list =
  match to_bson j with Bson.Document kvs -> kvs | _ -> []

(* What [Json.write] makes of [of_bson], without that value in between: it is what every list costs on its way to each client. The
   kinds that are not a matter of course go the long way, and so does whatever could look like a marker. *)
let rec write buf (b : Bson.t) =
  match b with
  | String s -> Json.write_string buf s
  | Int n when Float.abs (float_of_int n) < Json.int_cutoff -> Json.write_int buf n
  | Document fields -> write_doc buf fields
  | Array values -> Json.write_list buf write values
  | _ -> Json.write buf (of_bson b)

and write_doc buf fields =
  match fields with
  | [ (name, _) ] | [ (name, _); _ ] when String.starts_with ~prefix:"$" name -> Json.write buf (of_doc fields)
  | _ -> Json.write_object buf write fields

(* string entry points *)
let encode (b : Bson.t) : string = Json.text (fun buf -> write buf b)

let%test "a price is written as a price" = encode (Bson.array [ Bson.float 0.1; Bson.float 12.99; Bson.float 48.137154; Bson.float (1. /. 3.) ]) = "[0.1,12.99,48.137154,0.3333333333333333]"

let decode (s : string) : Bson.t = to_bson (Json.parse s)

(* ── EJSON codec ── *)
let%test "EJSON round-trips a mixed document" =
  let d =
    Bson.doc
      [ ("n", Bson.int 1); ("s", Bson.str "x"); ("when", Bson.Date 1000L);
        ("id", Bson.Object_id (String.make 24 'a')); ("xs", Bson.array [ Bson.int 1; Bson.bool true ]) ]
  in
  Bson.equal (decode (encode d)) d

let%test "EJSON escapes a marker-shaped document and round-trips it" =
  let d = Bson.doc [ ("$date", Bson.int 5) ] in
  Bson.equal (decode (encode d)) d

let%test "EJSON preserves Int64 type and magnitude beyond 2^53" =
  (* 2^53 + 1 is not representable as an IEEE-754 double — the old bare-Number encoding lost it *)
  let big = 9_007_199_254_740_993L in
  let d = Bson.doc [ ("small", Bson.Int64 7L); ("big", Bson.Int64 big) ] in
  match decode (encode d) with
  | Bson.Document [ ("small", Bson.Int64 7L); ("big", Bson.Int64 b) ] -> Int64.equal b big
  | _ -> false

let%test "EJSON keeps a whole number that is larger than 32 bits, which test_in_a_browser asks of JavaScript" =
  let text = {|[3000000000,-3000000000,2147483647,-2147483648,1700000000123,{"$type":"Timestamp","$value":[4294967295,1]}]|} in
  encode (decode text) = text

(* ── audit regressions ── *)
let%test "EJSON escapes a $value-first marker-shaped document (no silent type corruption)" =
  let d = Bson.doc [ ("$value", Bson.str "x"); ("$type", Bson.str "oid") ] in
  Bson.equal (decode (encode d)) d
