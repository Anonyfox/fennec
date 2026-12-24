(* What the wire carries is what the client has, so the hash is made of that text: documents with one hash are the same to the last
   digit, and one that has come over the wire still has the hash of the server's. Pure, and the same in the browser. *)
let fields kvs =
  let in_order = List.sort (fun (a, _) (b, _) -> String.compare a b) kvs in
  String.sub (Digest.to_hex (Digest.string (Ejson.encode (Bson.Document in_order)))) 0 12
