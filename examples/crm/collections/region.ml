(* The regions of the route — where a den is, as the sales trade divides the desert. A fixed list: a den
   in a region nobody drives to is a typo, and the importer says so. *)

let all = [ "North Rim"; "Salt Flats"; "Red Canyon"; "Oasis Belt"; "Dune Sea" ]

(* "Red Canyon" → "red-canyon", for a URL *)
let slug r = String.map (fun c -> if c = ' ' then '-' else Char.lowercase_ascii c) r
let of_slug s = List.find_opt (fun r -> slug r = s) all

let%test "a region is found again by its slug" = List.for_all (fun r -> of_slug (slug r) = Some r) all

(* what a person typed, matched without caring about case or stray spaces: " salt flats" → "Salt Flats" *)
let canonical s =
  let s = String.lowercase_ascii (String.trim s) in
  List.find_opt (fun r -> String.lowercase_ascii r = s) all

let%test "as somebody types it" = canonical "  red canyon " = Some "Red Canyon" && canonical "Moon Basin" = None
