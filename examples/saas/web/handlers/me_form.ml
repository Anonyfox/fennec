(* Your profile: your handle, and whether the Monday digest comes. *)
type t = {
  handle : string; [@trim] [@min_len (2, "Pick a handle of at least 2 characters")] [@max_len (24, "Keep your handle under 24 characters")]
  weekly_digest : bool;
}
[@@deriving model]
