(* What the models' indexes are for: a number names one order and a slug one product, whatever the code above them forgets,
   and no page reads every order to find a few of them. *)

open Fennec_testing

let product slug =
  { Product.id = ""; slug; name = "Ember Stove"; tagline = ""; description = ""; price = 12_900; category = Fire; stock = 1;
    featured = false }

let order ?(user = "") number =
  { Order.id = ""; number; email = "rumi@dunes.example"; name = "Rumi"; address = "1 Dune"; city = "X"; postcode = "1";
    country = "Y"; lines = []; subtotal = 0; shipping = 0; total = 0; status = Awaiting_payment; user; tracking = "";
    placed_at = 0. }

let () =
  run @@ fun () ->
  let refused f = raises f <> None in
  ignore (Order.create (order "FSC-1001" ~user:"rumi"));
  ignore (Order.create (order "FSC-1002" ~user:"rumi"));
  check "an order number is given once" (refused (fun () -> Order.create (order "FSC-1001")));
  ignore (Product.create (product "ember-stove"));
  check "a product's slug is taken once" (refused (fun () -> Product.create (product "ember-stove")));
  check "nothing reads every order or product to find some"
    (scans (fun () ->
         ignore (Order.where Order.([%q user = "rumi"]));
         ignore (Order.where Order.([%q status = Paid]));
         ignore (Product.where Product.([%q category = Fire]));
         ignore (Product.find_one Product.([%q slug = "ember-stove"])))
    = [])
