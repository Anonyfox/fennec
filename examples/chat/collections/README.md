# collections/

One collection per file — Meteor's `new Mongo.Collection`, typed. A plain record IS the model:

```ocaml
(* collections/note.ml *)
type t = {
  id : string;
  text : string;  [@trim] [@non_empty] [@max_len 500]
  at : float;
}
[@@deriving collection ~name:"notes"]
```

That derives the codec, typed field handles and the collection (with its validator). Then:

- **write** in a method (`web/methods/`): `Note.create { Note.id = ""; text; at = Unix.gettimeofday () }`
- **publish** in `server.ml`'s `setup`: `Pulse.publish Note.collection` (add `~where` to filter per
  user or per subscription params)
- **read live** in a component: `Pulse.connect ~path:"/ddp" ()` once, then
  `let ready = Pulse.subscribe ~name:"notes" () in let notes = Note.find ~sort:[%sort at desc] () in`
  and render `!notes` — it updates as the server pushes.

`fennec discover "TASK"` finds the rest (queries `[%q …]`, indexes `[%index …]`, projections).
