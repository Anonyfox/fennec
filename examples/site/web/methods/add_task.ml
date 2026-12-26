(* What a component may do on the server, as a typed function: it calls [Add_task.call ~title]. The body stays on the server with
   everything that only it uses (workflows, secrets, C), and [optimistic] is the browser's, which does this at once to the rows it has: the row is there
   immediately, and the server's takes its place. Without it the row is there a round trip later. *)
let access = public
let call ~(title : string) () : Task.t = Task.create { Task.id = ""; title; body = "" }
let optimistic ~title = Task.create { Task.id = ""; title; body = "" }
