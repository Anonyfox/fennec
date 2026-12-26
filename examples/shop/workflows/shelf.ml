(* The shelves — stock housekeeping: what counts as "low", the back room's restock workflow, and the weekly digest. *)

let low_threshold = 3

let low () =
  Product.where Product.([%q stock < low_threshold]) |> List.sort (fun (a : Product.t) b -> compare (a.stock, a.name) (b.stock, b.name))

(* put [n] more on the shelf (the back room's restock button) *)
let[@workflow] restock (slug : string) (n : int) =
  match Product.find_one Product.([%q slug = slug]) with
  | Some p -> Product.save { p with stock = p.stock + max 0 n }
  | None -> Fennec.not_found ()

(* Monday 07:00 UTC: tell the shopkeeper what to reorder — only when there is something to say *)
let[@cron "0 7 * * 1"] low_stock_digest () =
  match low () with [] -> () | products -> Low_stock.send_to (Fennec.Mail.Address.v ~name:"The Shopkeeper" "shopkeeper@fennec-supply.example") products
