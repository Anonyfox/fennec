(* What posting a den asks — the collection's own closed sets for region and den type (the <select>
   values are their wire names), and a REQUIRED salary band in whole acorns a year (the band's order is
   checked in [submit]). *)
type t = {
  title : string; [@trim] [@non_empty] [@max_len 90]
  summary : string; [@trim] [@non_empty] [@max_len 200]
  description : string; [@trim] [@non_empty] [@max_len 6000]
  region : Listing.region;
  den_type : Listing.den_type;
  remote : bool;
  salary_min : int; [@min 1] [@max 10_000_000]
  salary_max : int; [@min 1] [@max 10_000_000]
}
[@@deriving model]
