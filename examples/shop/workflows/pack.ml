(* The cart — it belongs to the BROWSER, not to an account. It rides in the signed session cookie as
   "slug:qty,slug:qty" (Paw.Session: stateless, tamper-proof, works logged out), and holds only WHICH
   products and HOW MANY — never a price. Every render prices it again from the catalog, so a price
   change shows up at once and a client can never name its own price.

   The merge rule, since a cart must survive signing in: there is nothing to merge. The session cookie is
   separate from the login cookie, so signing in or out leaves the cart exactly as it was; the order it
   becomes is stamped with whoever is signed in at checkout. *)

type item = { slug : string; qty : int }

let session_key = "cart"

(* a sane ceiling per line — the expedition needs one stove, not nine hundred *)
let max_qty = 10

let clamp q = max 0 (min max_qty q)

(* decode is total: a garbled or hand-edited cookie degrades to the items that still parse (merging
   repeats, dropping zeros) rather than an error page — the signature already stops forgery *)
let decode (s : string) : item list =
  String.split_on_char ',' s
  |> List.fold_left
       (fun acc part ->
         match String.split_on_char ':' part with
         | [ slug; q ] when slug <> "" -> (
           match int_of_string_opt q with
           | Some q when q > 0 -> (
             match List.assoc_opt slug acc with
             | Some prev -> (slug, clamp (prev + q)) :: List.remove_assoc slug acc
             | None -> (slug, clamp q) :: acc)
           | _ -> acc)
         | _ -> acc)
       []
  |> List.rev_map (fun (slug, qty) -> { slug; qty })

let encode (items : item list) : string =
  items |> List.filter (fun i -> i.qty > 0) |> List.map (fun i -> i.slug ^ ":" ^ string_of_int i.qty) |> String.concat ","

let%test "an empty cookie is an empty cart" = decode "" = [] && encode [] = ""

let qty_of slug items = match List.find_opt (fun i -> i.slug = slug) items with Some i -> i.qty | None -> 0

(* set a line to exactly [qty] (0 removes it), keeping the order lines were added in *)
let set slug qty items =
  let qty = clamp qty in
  if List.exists (fun i -> i.slug = slug) items then
    List.filter_map (fun i -> if i.slug = slug then (if qty = 0 then None else Some { i with qty }) else Some i) items
  else if qty = 0 then items
  else items @ [ { slug; qty } ]

let add slug n items = set slug (qty_of slug items + n) items

let count items = List.fold_left (fun n i -> n + i.qty) 0 items

(* ── the cart on a request ─────────────────────────────────────────────────────────────────────────── *)

let of_conn c = decode (Option.value (Paw.Session.get c session_key) ~default:"")
let save items c = Paw.Session.set c session_key (encode items)
let change c how = ignore (save (how (of_conn c)) c)
let clear c = Paw.Session.delete c session_key

(* the cart of the request being rendered (a page or a form view); empty outside a render *)
let current () = match Paw.Conn.current () with Some c -> of_conn c | None -> []

(* ── pricing — always against the live catalog ─────────────────────────────────────────────────────── *)

type line = { product : Product.t; qty : int; total : Money.cents; short : bool (* more wanted than on the shelf *) }

let%test "decode merges repeats, drops junk and zeros, clamps" =
  decode "goggles:2,,bad,stove:0,goggles:3,x:abc,shovel:99"
  = [ { slug = "goggles"; qty = 5 }; { slug = "shovel"; qty = 10 } ]

let%test "encode ∘ decode round-trips" =
  let items = [ { slug = "a"; qty = 1 }; { slug = "b"; qty = 4 } ] in
  decode (encode items) = items

let%test "set keeps order, 0 removes, add accumulates" =
  let c = [] |> add "a" 1 |> add "b" 2 |> add "a" 2 in
  c = [ { slug = "a"; qty = 3 }; { slug = "b"; qty = 2 } ] && set "a" 0 c = [ { slug = "b"; qty = 2 } ] && count c = 5

type priced = { lines : line list; subtotal : Money.cents; shipping : Money.cents; total : Money.cents; count : int }

(* a slug the catalog no longer has (a product was deleted) simply drops out of the priced cart *)
let price (items : item list) : priced =
  let lines =
    List.filter_map
      (fun (i : item) ->
        Product.find_one Product.([%q slug = i.slug])
        |> Option.map (fun (p : Product.t) ->
               { product = p; qty = i.qty; total = Money.line ~unit_price:p.price ~qty:i.qty; short = i.qty > p.stock }))
      items
  in
  let subtotal = List.fold_left (fun s (l : line) -> s + l.total) 0 lines in
  let shipping = Money.shipping ~subtotal in
  { lines; subtotal; shipping; total = subtotal + shipping; count = List.fold_left (fun n (l : line) -> n + l.qty) 0 lines }
