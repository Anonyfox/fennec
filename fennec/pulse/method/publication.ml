(* A publication's contract: its wire name and the codec of its subscription params. *)

type 'p t = { name : string; params : 'p Sift.args }

let define name ~params = { name; params }
let name p = p.name
let encode p v = Sift.encode_args p.params v
let decode p params = Result.to_option (Sift.decode_args p.params params)

(* two subscriptions are one if the server is asked the same, so it is what the wire says that counts *)
let key name params = name ^ "|" ^ String.concat "," (List.map Fennec_ddp.Ejson.encode params)

let%test "a subscription is another one if its params are, however near they lie" =
  let key = key "events" in
  key [ Bson.float 1766563300.123 ] = key [ Bson.float 1766563300.123 ]
  && key [ Bson.float 1766563300.123 ] <> key [ Bson.float 1766563300.124 ]
  && key [ Bson.array [ Bson.str {|a","b|} ] ] <> key [ Bson.array [ Bson.str "a"; Bson.str "b" ] ]
  && key [ Bson.str "a"; Bson.str "b" ] <> key [ Bson.str {|a","b|} ]

let totals = "fennec_totals"
let total n = [ ("n", Bson.int n) ]
let total_of document = Option.value (Bson.get_int document "n") ~default:0
