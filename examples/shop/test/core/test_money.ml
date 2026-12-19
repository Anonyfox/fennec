(* Money (collections/money.ml) — the one place cents become text and the shipping rule lives. Its tests
   sit here, not inline, because collections is isomorphic (a component may render a price in the
   browser) — the js-physics rule. *)
let check msg c = if c then Printf.printf "  ok: %s\n%!" msg else (Printf.printf "  FAIL: %s\n%!" msg; exit 1)

let () =
  check "zero, cents, dollars" (Money.format 0 = "$0.00" && Money.format 5 = "$0.05" && Money.format 1250 = "$12.50");
  check "thousands are grouped" (Money.format 124_000 = "$1,240.00" && Money.format 100_000_000 = "$1,000,000.00");
  check "no grouping below a thousand" (Money.format 99_999 = "$999.99");
  check "a negative amount (a refund line) is signed" (Money.format (-300) = "-$3.00" && Money.format (-5) = "-$0.05");
  check "decimal is machine-plain" (Money.decimal 4800 = "48.00" && Money.decimal 124_005 = "1240.05" && Money.decimal (-7) = "-0.07");
  check "a line is quantity × unit price" (Money.line ~unit_price:1_999 ~qty:3 = 5_997);
  check "an empty pack ships for nothing" (Money.shipping ~subtotal:0 = 0);
  check "a cent under the threshold pays flat shipping" (Money.shipping ~subtotal:(Money.free_shipping_from - 1) = Money.flat_shipping);
  check "at the threshold shipping is free" (Money.shipping ~subtotal:Money.free_shipping_from = 0);
  Printf.printf "money: all checks passed\n%!"
