(* A product in the catalog. [price] is integer cents (see Money); [stock] is what is left on the shelf
   and the ONE number the placement workflow guards — it can never go below zero (the codec refuses a
   negative, and place_order checks before it decrements, inside one transaction). [slug] is the URL
   (/gear/<slug>) and the image name (/gear/<slug>-400.webp), so it is unique and URL-safe. *)

type category = Eyewear | Digging | Fire | Signals | Water | Shelter [@@deriving model]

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

(* every category, in shelf order — the nav and the filter both list them *)
let categories = [ Eyewear; Digging; Fire; Signals; Water; Shelter ]

(* the URL word for a category (/category/fire) — the same string the wire uses *)
let category_slug = function
  | Eyewear -> "eyewear" | Digging -> "digging" | Fire -> "fire"
  | Signals -> "signals" | Water -> "water" | Shelter -> "shelter"

let category_of_slug s = List.find_opt (fun c -> category_slug c = s) categories

let category_label = function
  | Eyewear -> "Eyewear" | Digging -> "Digging" | Fire -> "Fire & cooking"
  | Signals -> "Signals" | Water -> "Water" | Shelter -> "Shelter"

(* the image of a product at a width the pipeline built (see the root dune: 400 and 800) *)
let image (p : t) (w : int) = Printf.sprintf "/gear/%s-%d.webp" p.slug w
