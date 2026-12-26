(* The app's task model — ONE form: a plain record with the validation catalog inline as attributes.
   No builder, no Fields module by hand — [@@deriving collection] generates the codec, the
   typed Fields handles, the collection (+ $jsonSchema validator), all from this. Shared verbatim by
   the server binary and the JS bundle. A renamed field is a compile error everywhere it's used. *)

type t = {
  id : string;
  title : string;  [@trim] [@non_empty] [@max_len 200]
  body : string;   [@trim]
}
[@@deriving collection ~name:"tasks"]

(* what the list shows of a task: its publication sends no more (server.ml), and the list reads no more *)
let line = [%fields title]

(* declared indexes — co-located, reconciled at boot (Meteor's Tasks.createIndex, typed) *)
let () = [%index title]
