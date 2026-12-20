(* What the den form asks: the den's facts, and (a manager only) whose patch it is. Tags are typed as one
   line, "water, rope; lamps". The workflow re-checks every field against Den's own codec. *)
type t = {
  name : string; [@trim] [@non_empty "A den needs a name"] [@max_len (80, "Keep the name under 80 characters")]
  region : string; [@one_of (Region.all, "Pick one of the route's regions")]
  size : string; [@one_of (Den.sizes, "A den is a burrow, a warren or a colony")]
  tags : string; [@max_len (200, "Keep the tags under 200 characters")]
  phone : string; [@trim] [@max_len (40, "That phone number is too long")]
  owner : string option;  (* only a manager's form has the picker: a rep's posts no owner at all *)
}
[@@deriving model]
