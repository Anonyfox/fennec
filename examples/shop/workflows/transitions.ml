(* An order's lifecycle after placement. The state machine is ONE match ([next]) — a transition the
   table does not list is illegal, and the back room only ever offers the buttons [next] allows. Each
   move is its own small workflow (so it commits or rolls back on its own) with its own [@after] email. *)

type action = Mark_paid | Ship | Deliver | Cancel

let next (s : Order.status) (a : action) : Order.status option =
  match (s, a) with
  | Awaiting_payment, Mark_paid -> Some Paid
  | Paid, Ship -> Some Shipped
  | Shipped, Deliver -> Some Delivered
  | (Awaiting_payment | Paid), Cancel -> Some Cancelled
  | _ -> None

let%test "the state machine: only listed moves are legal" =
  next Awaiting_payment Mark_paid = Some Paid
  && next Awaiting_payment Ship = None
  && next Paid Ship = Some Shipped
  && next Shipped Cancel = None
  && next Delivered Deliver = None
  && next Cancelled Mark_paid = None

(* the moves an order in [s] offers — what the back room renders as buttons *)
let actions (s : Order.status) = List.filter (fun a -> next s a <> None) [ Mark_paid; Ship; Deliver; Cancel ]

let%test "an order offers exactly the buttons its state allows" =
  actions Awaiting_payment = [ Mark_paid; Cancel ] && actions Paid = [ Ship; Cancel ] && actions Shipped = [ Deliver ]
  && actions Delivered = [] && actions Cancelled = []

let action_label = function Mark_paid -> "Mark paid" | Ship -> "Ship" | Deliver -> "Mark delivered" | Cancel -> "Cancel"
let action_slug = function Mark_paid -> "paid" | Ship -> "ship" | Deliver -> "deliver" | Cancel -> "cancel"
let action_of_slug s = List.find_opt (fun a -> action_slug a = s) [ Mark_paid; Ship; Deliver; Cancel ]

exception Illegal of Order.status * action

(* re-read the order inside the transaction (the button may be stale) and apply the move or refuse *)
let move (id : string) (a : action) (change : Order.t -> Order.t) : Order.t =
  match Order.find_one Order.([%q id = id]) with
  | None -> failwith ("no order " ^ id)
  | Some o -> (
    match next o.status a with
    | None -> raise (Illegal (o.status, a))
    | Some status -> Order.save (change { o with status }))

(* a fake but plausible tracking number, stable per order *)
let tracking_for (o : Order.t) = Printf.sprintf "DSRT-%s-%04d" (String.sub o.number 4 (String.length o.number - 4)) (Hashtbl.hash o.id mod 10_000)

let[@workflow] mark_paid id = move id Mark_paid Fun.id
let[@workflow] ship id = move id Ship (fun o -> { o with tracking = tracking_for o })
let[@workflow] deliver id = move id Deliver Fun.id

(* cancelling puts the held stock back on the shelf — in the same transaction as the status change *)
let[@workflow] cancel id =
  let o = move id Cancel Fun.id in
  List.iter
    (fun (l : Order.Line.t) ->
      match Product.find_one Product.([%q slug = l.slug]) with
      | Some p -> ignore (Product.save { p with stock = p.stock + l.qty })
      | None -> () (* the product left the catalog; nothing to return it to *))
    o.lines;
  o

let[@after mark_paid] paid_mail (o : Order.t) = Mails.send (Mails.paid o)
let[@after ship] shipped_mail (o : Order.t) = Mails.send (Mails.shipped o)
let[@after cancel] cancelled_mail (o : Order.t) = Mails.send (Mails.cancelled o)

(* the dispatcher the back room's one POST route calls *)
let apply (id : string) : action -> Order.t = function
  | Mark_paid -> mark_paid id | Ship -> ship id | Deliver -> deliver id | Cancel -> cancel id
