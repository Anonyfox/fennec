(* What the checkout form asks — ONE Sift model. Its refinements are the server's validation AND the
   inputs' HTML5 constraints (Form.input_attrs reads them), so the two can never disagree. No card fields:
   payment happens after placement, through the seam (workflows/payments.ml). *)
type t = {
  email : string; [@trim] [@non_empty] [@email] [@max_len 120]
  name : string; [@trim] [@non_empty] [@max_len 80]
  address : string; [@trim] [@non_empty] [@max_len 200]
  city : string; [@trim] [@non_empty] [@max_len 80]
  postcode : string; [@trim] [@non_empty] [@max_len 16]
  country : string; [@trim] [@non_empty] [@max_len 60]
}
[@@deriving model]
