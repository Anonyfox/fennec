(* The POST /v1/trails wire payload — ONLY what the caller sends. A separate type from Trail on
   purpose (the blog's Draft pattern): a new trail has no created_at/clicks/tombstone, and [slug] is
   optional on the wire — absent means "generate one for me"; the route fills everything else in.
   [@@deriving model] gives the codec (the wire contract) with no collection. *)

type t = {
  url : string;  [@trim] [@non_empty] [@url] [@max_len 2048]
  slug : string option;  (* absent/null = generate; present = the custom slug (route-validated) *)
}
[@@deriving model]
