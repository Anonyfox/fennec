(* What signing up asks: a handle (how the pack sees you), an email and a password. [invite] carries an
   invite link's token through the form, so a brand-new packmate signs up and joins in one step. *)
type t = {
  handle : string; [@trim] [@min_len (2, "Pick a handle of at least 2 characters")] [@max_len (24, "Keep your handle under 24 characters")]
  email : string; [@trim] [@non_empty "Your email, please"] [@email "That doesn't look like an email address"] [@max_len 120]
  password : string; [@min_len (8, "Use at least 8 characters")] [@max_len 200]
  invite : string; [@trim] [@max_len 200]
}
[@@deriving model]
