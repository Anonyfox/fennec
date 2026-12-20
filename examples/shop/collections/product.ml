(* A product in the catalog. [price] is integer cents (see Money); [stock] is what is left on the shelf
   and the ONE number the placement workflow guards — it can never go below zero (the codec refuses a
   negative, and place_order checks before it decrements, inside one transaction). [slug] is the URL
   (/gear/<slug>) and the image name (/gear/<slug>-400.webp), so it is unique and URL-safe. *)

(* in shelf order — the nav and the filter both list [categories]; [category_slug] is the URL word
   (/category/fire), the same string the wire stores *)
type category = Eyewear | Digging | Fire [@label "Fire & cooking"] | Signals | Water | Shelter [@@deriving model]

type t = {
  id : string;
  slug : string; [@slug]
  name : string; [@trim] [@non_empty] [@max_len 80]
  tagline : string; [@trim] [@max_len 140]
  description : string; [@trim] [@max_len 4000]
  price : int; [@min 0]
  category : category;
  stock : int; [@min 0]
  featured : bool;
}
[@@deriving collection ~name:"products"]

let () = [%index unique slug]
let () = [%index category]

(* the image of a product at a width the pipeline built (see the root dune: 400 and 800) *)
let image (p : t) (w : int) = Printf.sprintf "/gear/%s-%d.webp" p.slug w
