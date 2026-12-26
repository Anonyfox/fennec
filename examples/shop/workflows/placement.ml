(* Placing an order — THE transaction of the shop. Everything below runs as one unit: re-check every
   line against the shelf, take the stock, write the order. If any step raises — a line sold out while
   the buyer typed their address, an invalid field — NOTHING is written: no stock moves, no order exists,
   no email goes out (the confirmation is an [@after] reaction, delivered only once this commits).

   Two buyers racing for the last ember stove run here one at a time on every backend (a held write
   transaction), so exactly one wins and the stock never goes below zero — test/system proves it with a
   real race. *)

(* who is buying, from the checkout form *)
type buyer = { email : string; name : string; address : string; city : string; postcode : string; country : string; user : string }

(* the products that could not be had in the wanted quantity — the checkout re-renders with them *)
exception Sold_out of string list

let next_number () = Printf.sprintf "FSC-%d" (1001 + Order.count [])

let[@workflow] place_order (b : buyer) (items : Pack.item list) =
  if items = [] then failwith "the cart is empty";
  (* read every line fresh INSIDE the transaction — the cart page's numbers may be minutes old *)
  let lines =
    List.map
      (fun (i : Pack.item) ->
        match Product.find_one Product.([%q slug = i.slug]) with
        | Some p -> (p, i.qty)
        | None -> raise (Sold_out [ i.slug ]))
      items
  in
  (match List.filter (fun ((p : Product.t), q) -> p.stock < q) lines with
   | [] -> ()
   | short -> raise (Sold_out (List.map (fun ((p : Product.t), _) -> p.name) short)));
  List.iter (fun ((p : Product.t), q) -> ignore (Product.save { p with stock = p.stock - q })) lines;
  let snapshot = List.map (fun ((p : Product.t), qty) -> { Order.Line.slug = p.slug; name = p.name; unit_price = p.price; qty }) lines in
  let subtotal = List.fold_left (fun s (l : Order.Line.t) -> s + Money.line ~unit_price:l.unit_price ~qty:l.qty) 0 snapshot in
  let shipping = Money.shipping ~subtotal in
  Order.create
    { Order.id = ""; number = next_number (); email = b.email; name = b.name; address = b.address; city = b.city;
      postcode = b.postcode; country = b.country; lines = snapshot; subtotal; shipping; total = subtotal + shipping;
      status = Awaiting_payment; user = b.user; tracking = ""; placed_at = Unix.gettimeofday () }

let%test "an empty cart never reaches the database" =
  let b = { email = "a@b.example"; name = "A"; address = "x"; city = "y"; postcode = "1"; country = "z"; user = "" } in
  try ignore (place_order b []); false with Failure _ -> true

(* where the mails of an order go *)
let mailbox (o : Order.t) = Fennec.Mail.Address.v ~name:o.name o.email

(* the confirmation — an effect of the COMMITTED order, through the outbox *)
let[@after place_order] confirm (o : Order.t) = Order_confirmed.send_to (mailbox o) o
