(* The back room's product form — what a shopkeeper types. Close to Product.t but not the same: the price
   is typed in dollars ("48.00") and becomes cents in [submit], the category arrives as its URL word, and
   there is no id. Its own model, so the catalog's codec stays the single truth for what is STORED. *)
type t = {
  name : string; [@trim] [@non_empty] [@max_len 80]
  slug : string; [@trim] [@slug]
  tagline : string; [@trim] [@max_len 140]
  description : string; [@trim] [@max_len 4000]
  price : string; [@trim] [@non_empty] [@max_len 12]
  category : string; [@one_of [ "eyewear"; "digging"; "fire"; "signals"; "water"; "shelter" ]]
  stock : int; [@min 0]
  featured : bool;
}
[@@deriving model]

(* "48", "48.5", "48.50", "$1,048.00" → cents; anything else → None. Never a float. *)
let cents_of_string (s : string) : int option =
  let s = String.concat "" (String.split_on_char ',' (String.trim s)) in
  let s = if String.length s > 0 && s.[0] = '$' then String.sub s 1 (String.length s - 1) else s in
  let digits x = x <> "" && String.for_all (function '0' .. '9' -> true | _ -> false) x in
  match String.split_on_char '.' s with
  | [ d ] when digits d -> Some (int_of_string d * 100)
  | [ d; c ] when digits d && digits c && String.length c <= 2 ->
    Some ((int_of_string d * 100) + int_of_string (if String.length c = 1 then c ^ "0" else c))
  | _ -> None

let%test "dollars to cents, exactly" =
  cents_of_string "48" = Some 4800 && cents_of_string "48.5" = Some 4850 && cents_of_string "48.05" = Some 4805
  && cents_of_string "$1,048.00" = Some 104800 && cents_of_string "0.99" = Some 99

let%test "anything else is refused, not guessed" =
  cents_of_string "48.555" = None && cents_of_string "abc" = None && cents_of_string "" = None
  && cents_of_string "-3" = None && cents_of_string "4.8e1" = None
