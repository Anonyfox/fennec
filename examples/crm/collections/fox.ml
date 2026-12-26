(* A fox — a person at a den: who you ask for, and how to reach them. [owner] is the den's owner, carried
   like a deal's (and moved with it on a handover, book.ml): so "my people" is one live query, and a
   rep's table of foxes updates the moment a den changes hands. *)

type t = {
  id : string;
  den : string;
  name : string; [@trim] [@non_empty "A contact needs a name"] [@max_len (80, "Keep the name under 80 characters")]
  email : string; [@trim] [@lowercase] [@email "Not an email address"]
  title : string; [@trim] [@max_len (60, "Keep the title under 60 characters")]
  owner : string;
  batch : string;
  created_at : float;
}
[@@deriving collection ~name:"foxes"]

let () = [%index den; owner; batch]

(* a den's people — the den's id *)
let of_den = Pulse.Publication.define "den.foxes" ~params:(Sift.a1 Sift.string)
