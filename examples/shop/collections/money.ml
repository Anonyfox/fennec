(* Money is INTEGER CENTS, everywhere — a price, a line, a total. There is no float in the shop: 0.1 +
   0.2 is a bug report waiting to happen, and a cent lost in rounding is a cent someone notices. This
   module is the one place cents become text, and the one place the shipping rule lives. *)

type cents = int

(* "$12.50" — thousands grouped ("$1,240.00"), negative amounts signed ("-$3.00", a refund line) *)
let format (c : cents) : string =
  let sign = if c < 0 then "-" else "" in
  let c = abs c in
  let dollars = string_of_int (c / 100) in
  let n = String.length dollars in
  let b = Buffer.create (n + 4) in
  String.iteri (fun i ch -> if i > 0 && (n - i) mod 3 = 0 then Buffer.add_char b ','; Buffer.add_char b ch) dollars;
  Printf.sprintf "%s$%s.%02d" sign (Buffer.contents b) (c mod 100)

(* a line's total — quantity times the unit price, still cents *)
let line ~(unit_price : cents) ~(qty : int) : cents = unit_price * qty

(* flat-rate shipping, free from $150 — the rule a cart and an order both price with *)
let free_shipping_from : cents = 15_000
let flat_shipping : cents = 900

let shipping ~(subtotal : cents) : cents = if subtotal = 0 || subtotal >= free_shipping_from then 0 else flat_shipping

(* "48.00" — the plain decimal a machine reads (schema.org Offer.price, a provider's amount field) *)
let decimal (c : cents) : string = Printf.sprintf "%s%d.%02d" (if c < 0 then "-" else "") (abs c / 100) (abs c mod 100)
