(* Founding a pack asks two names: the pack's and its first board's — refused in the words the
   workflows use (collections/names.ml), so the form and the server say the same thing. *)
type t = {
  name : string; [@trim] [@non_empty "Give the pack a name"] [@max_len (120, "Keep the pack under 120 characters")]
  first_board : string; [@trim] [@non_empty "Give the board a name"] [@max_len (120, "Keep the board under 120 characters")]
}
[@@deriving model]
