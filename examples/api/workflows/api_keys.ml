(* Making keys, and knowing them again. *)

module Pulse = Fennec.Pulse

let hash key = Digestif.SHA256.(to_hex (digest_string key))

(* With a beginning of its own, a key that got into a repository can be searched for. *)
let make ~name =
  let key = "trl_" ^ Pulse.Random.secret ~n:40 () in
  (key, Api_key.create { id = ""; name; prefix = String.sub key 0 12; hash = hash key; created_at = Stamp.now (); revoked = false })

let of_token token =
  let hash = hash token in
  Api_key.(find_one [%q hash = hash])

let revoke (key : Api_key.t) = ignore (Api_key.save { key with revoked = true })
