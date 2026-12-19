(* Id generation. Meteor mints 17-char "unmistakable character" string ids by default; we also
   offer 24-hex ObjectIds. The randomness source is a parameter ([rng n] returns an int in [0,n))
   so tests can inject a deterministic stream and a JS build can plug in Math.random — the logic
   itself stays pure. *)

let unmistakable = "23456789ABCDEFGHJKLMNPQRSTWXYZabcdefghijkmnopqrstuvwxyz"
let hex_digits = "0123456789abcdef"

(* default randomness: a SELF-SEEDED generator of the id module's own, one per domain. Never the bare
   [Stdlib.Random]: OCaml 5 seeds it with a FIXED value unless something calls [self_init], so every
   process — and every browser tab — would mint the SAME id sequence (two clients' optimistic inserts
   colliding on one _id, a later insert overwriting an earlier one). [make_self_init] draws on the OS
   entropy source natively and on crypto.getRandomValues under js_of_ocaml; the global generator is
   left alone. *)
let state = Domain.DLS.new_key (fun () -> Random.State.make_self_init ())
let default_rng n = Random.State.int (Domain.DLS.get state) n

let random_id ?(n = 17) ?(rng = default_rng) () =
  let len = String.length unmistakable in
  String.init n (fun _ -> unmistakable.[rng len])

let object_id ?(rng = default_rng) () =
  String.init 24 (fun _ -> hex_digits.[rng 16])
