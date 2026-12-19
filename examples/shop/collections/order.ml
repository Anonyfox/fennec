(* An order — written ONCE by the placement workflow, then only moved along its lifecycle by the
   transition workflows (workflows/transitions.ml). The lines are a SNAPSHOT: name and unit price are
   copied onto the order at placement, so a later price change or a renamed product never rewrites what
   a customer bought. [user] is the signed-in buyer's id, "" for a guest (guests check out with an email). *)

(* the lifecycle — the state machine itself lives in Transitions.next, as a match *)
type status = Awaiting_payment | Paid | Shipped | Delivered | Cancelled [@@deriving model]

(* one line of the snapshot *)
module Line = struct
  type t = {
    slug : string;
    name : string;
    unit_price : int; [@min 0]
    qty : int; [@min 1]
  }
  [@@deriving model]
end

type t = {
  id : string;
  number : string;
  email : string; [@trim] [@email]
  name : string; [@trim] [@non_empty] [@max_len 80]
  address : string; [@trim] [@non_empty] [@max_len 200]
  city : string; [@trim] [@non_empty] [@max_len 80]
  postcode : string; [@trim] [@non_empty] [@max_len 16]
  country : string; [@trim] [@non_empty] [@max_len 60]
  lines : Line.t list;
  subtotal : int; [@min 0]
  shipping : int; [@min 0]
  total : int; [@min 0]
  status : status;
  user : string;
  tracking : string;
  placed_at : float;
}
[@@deriving collection ~name:"orders"]

let () = [%index unique number]
let () = [%index user]
let () = [%index status]

let status_label = function
  | Awaiting_payment -> "Awaiting payment" | Paid -> "Paid" | Shipped -> "Shipped"
  | Delivered -> "Delivered" | Cancelled -> "Cancelled"

let status_slug = function
  | Awaiting_payment -> "awaiting_payment" | Paid -> "paid" | Shipped -> "shipped"
  | Delivered -> "delivered" | Cancelled -> "cancelled"

let statuses = [ Awaiting_payment; Paid; Shipped; Delivered; Cancelled ]
let status_of_slug s = List.find_opt (fun st -> status_slug st = s) statuses

(* how many items the order holds *)
let item_count (o : t) = List.fold_left (fun n (l : Line.t) -> n + l.qty) 0 o.lines
