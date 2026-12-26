(* A board — one project's kanban inside a pack. *)

type t = {
  id : string;
  pack : string;
  name : string; [@trim] [@non_empty] [@max_len 60]
  created_at : float;
}
[@@deriving collection ~name:"boards"]

let () = [%index pack]

(* a pack's boards *)
let of_pack = Pulse.Publication.define "pack.boards" ~params:(Sift.a1 Sift.string)
