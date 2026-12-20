(* What applying asks besides the CV (a file part, checked by Applying.check): a name, an email the
   employer can answer, and a note. *)
type t = {
  name : string; [@trim] [@non_empty] [@max_len 80]
  email : string; [@trim] [@non_empty] [@email] [@max_len 120]
  note : string; [@trim] [@max_len 2000]
}
[@@deriving model]
