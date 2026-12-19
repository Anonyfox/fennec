(* The shop's emails — plain text, one function each. They are SENT from [@after] reactions to the
   workflows (place_order, ship, cancel …), so they go through the transactional outbox: written in the
   same commit as the order change, delivered by the resident worker afterwards, and never sent for a
   change that rolled back. With MAIL_URL unset (dev) every message is logged to stdout. *)

module Mail = Fennec.Mail

let shop = Mail.Address.v ~name:"Fennec Supply Co." "orders@fennec-supply.example"
let shopkeeper = Mail.Address.v ~name:"The Shopkeeper" "shopkeeper@fennec-supply.example"

(* where links in an email point — Paw.Url knows each endpoint's real address (the dev port under
   `fennec dev`, FENNEC_URL / FENNEC_URL_ADMIN in production) *)
let order_url (o : Order.t) = Paw.Url.absolute ("/orders/" ^ o.id)

let lines_text (o : Order.t) =
  o.lines
  |> List.map (fun (l : Order.Line.t) ->
         Printf.sprintf "  %d × %-28s %10s" l.qty l.name (Money.format (Money.line ~unit_price:l.unit_price ~qty:l.qty)))
  |> String.concat "\n"

let totals_text (o : Order.t) =
  Printf.sprintf "  %-32s %10s\n  %-32s %10s\n  %-32s %10s" "Subtotal" (Money.format o.subtotal) "Shipping"
    (if o.shipping = 0 then "free" else Money.format o.shipping)
    "Total" (Money.format o.total)

let to_buyer (o : Order.t) ~subject ~body =
  Mail.make ~from:shop ~to_:[ Mail.Address.v ~name:o.name o.email ] ~subject ~text:body ()

let send m = match Mail.send m with Ok () -> () | Error e -> prerr_endline ("mail: " ^ Mail.string_of_error e)

let confirmation (o : Order.t) =
  to_buyer o
    ~subject:(Printf.sprintf "Order %s — we've got it" o.number)
    ~body:
      (Printf.sprintf
         "Hi %s,\n\n\
          Thanks for outfitting with us. Your order %s is in, and the gear is set aside for you.\n\n\
          %s\n\n%s\n\n\
          It ships once payment arrives — we'll write again when it's on its way.\n\
          Your order, any time: %s\n\n\
          — Fennec Supply Co., outfitting desert expeditions since forever\n"
         o.name o.number (lines_text o) (totals_text o) (order_url o))

let paid (o : Order.t) =
  to_buyer o
    ~subject:(Printf.sprintf "Order %s — payment received" o.number)
    ~body:(Printf.sprintf "Hi %s,\n\nPayment for order %s (%s) arrived. We're packing it now.\n\n%s\n" o.name o.number (Money.format o.total) (order_url o))

let shipped (o : Order.t) =
  to_buyer o
    ~subject:(Printf.sprintf "Order %s is on its way" o.number)
    ~body:
      (Printf.sprintf "Hi %s,\n\nOrder %s left the den today.\nTracking number: %s\n\n%s\n\n%s\n" o.name o.number
         o.tracking (lines_text o) (order_url o))

let cancelled (o : Order.t) =
  to_buyer o
    ~subject:(Printf.sprintf "Order %s was cancelled" o.number)
    ~body:
      (Printf.sprintf
         "Hi %s,\n\nOrder %s has been cancelled and nothing will be charged. If that's a surprise, just reply \
          to this email.\n\n%s\n"
         o.name o.number (order_url o))

let low_stock (products : Product.t list) =
  Mail.make ~from:shop ~to_:[ shopkeeper ]
    ~subject:(Printf.sprintf "Low stock: %d item%s to reorder" (List.length products) (if List.length products = 1 then "" else "s"))
    ~text:
      ("These are running low (under 3 on the shelf):\n\n"
      ^ (products |> List.map (fun (p : Product.t) -> Printf.sprintf "  %-30s %d left" p.name p.stock) |> String.concat "\n")
      ^ "\n\nRestock them in the back room: " ^ Paw.Url.absolute ~endpoint:"admin" "/stock" ^ "\n")
    ()
