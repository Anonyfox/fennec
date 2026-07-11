(* The POST /v1/keys wire payload — who/what the key is for. The route mints the secret itself;
   a caller never chooses key material. *)

type t = { name : string [@trim] [@non_empty] [@max_len 80] } [@@deriving model]
