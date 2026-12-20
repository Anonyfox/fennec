(* The request a storefront page is rendering, read the server way. This is a STATIC app (main.mlx:
   [let static = true]): its pages run only on the server — no bundle, no client copy — so a page reads
   the session, the signed-in user and the database directly, like a PHP or Rails view. *)

let signed_in () = Fennec.Accounts.me () <> None

(* the cart, priced against the live catalog *)
let cart () = Pack.price (Pack.current ())


(* where the shop lives, for canonical / Open Graph / JSON-LD URLs *)
let site () = Paw.Url.base ()
