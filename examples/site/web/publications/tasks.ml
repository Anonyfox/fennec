(* The tasks, live: a component has them with [Tasks.live ()]. This file is all there is to it, who may see them and which they are. Of
   each only the title is sent (Meteor's { fields: { title: 1 } }), so [task#title] works and [task#body] is a compile error. *)
let access = public
let query () = Task.query ~where:Task.([%q title <> ""]) ~sort:Task.([%sort title asc]) () |> Pulse.fields Task.line
