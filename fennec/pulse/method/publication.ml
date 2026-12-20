(* A publication's contract: its wire name and the codec of its subscription params. *)

type 'p t = { name : string; params : 'p Sift.args }

let define name ~params = { name; params }
let name p = p.name
let encode p v = Sift.encode_args p.params v
let decode p params = Result.to_option (Sift.decode_args p.params params)
