(* The POST /v1/webhooks wire payload — where to deliver, and optionally how often ([every_n]
   absent = every click). The secret is never on the wire inbound: the service mints it. *)

type t = {
  url : string;  [@trim] [@non_empty] [@url] [@max_len 2048]
  every_n : int option;  (* absent = 1 (every click); route-validated ≥ 1 *)
}
[@@deriving model]
