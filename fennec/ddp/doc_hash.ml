(* What the wire carries is what the client has, so the hash is made of that text: documents with one hash are the same to the last
   digit, and one that has come over the wire still has the hash of the server's. Pure, and the same in the browser. *)
let fields kvs =
  let in_order = List.sort (fun (a, _) (b, _) -> String.compare a b) kvs in
  String.sub (Digest.to_hex (Digest.string (Ejson.encode (Bson.Document in_order)))) 0 12

let%test "doc hash: field order does not matter; values do" =
  fields [ ("a", Bson.int 1); ("b", Bson.str "x") ] = fields [ ("b", Bson.str "x"); ("a", Bson.int 1) ]
  && fields [ ("a", Bson.int 1) ] <> fields [ ("a", Bson.int 2) ]
  && fields [ ("seen", Bson.float 1766563300.) ] <> fields [ ("seen", Bson.float 1766563900.5) ]
  && fields [ ("a", Bson.str {|x",b:"y|}) ] <> fields [ ("a", Bson.str "x"); ("b", Bson.str "y") ]

let%test "doc hash: a document has the same one before and after the wire" =
  let document =
    [ ("whole", Bson.float 1e6); ("part", Bson.float 0.1); ("large", Bson.Int64 9_007_199_254_740_993L); ("at", Bson.Date 1766563300123L);
      ("in", Bson.doc [ ("name", Bson.Symbol "s"); ("none", Bson.Null) ]) ]
  in
  let same arrived = fields arrived = fields document in
  match Message.decode (Message.encode (Added { collection = "c"; id = "1"; fields = document; sub = None })) with
  | Added { fields = arrived; _ } -> same arrived
  | _ -> false

(* An open page has its own copy of this code, which can be older than the server's. *)
let%test "doc hash: fingerprint value is stable (wire contract)" =
  fields [ ("name", Bson.str "Ada"); ("age", Bson.int 36) ] = "54818a7623c9"
