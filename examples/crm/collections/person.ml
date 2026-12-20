(* A person as typed into the "someone new at this den" row — the wire shape of the add_fox method, and
   the browser's own check before it sends (the server re-checks against Fox's codec). *)
type t = {
  name : string; [@trim] [@non_empty "A contact needs a name"] [@max_len (80, "Keep the name under 80 characters")]
  email : string; [@trim] [@email "Not an email address"]
  title : string; [@trim] [@max_len (60, "Keep the title under 60 characters")]
}
[@@deriving model]
