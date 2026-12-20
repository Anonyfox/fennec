(* The request a handler page is rendering, read the server way: who is asking, in which role, and the
   den or batch the URL names. *)
module Accounts = Fennec.Accounts

let uid () = Option.value (Option.bind (Paw.Conn.current ()) Accounts.user_id) ~default:""
let staff () = Access.staff (uid ())
let role () = Option.map (fun (s : Staff.t) -> s.role) (staff ())
let handle () = match staff () with Some s -> s.handle | None -> ""
let param k = Option.value (Fur.param k) ~default:""

(* the value an input shows: what was just typed (a re-render after an error), else the stored value *)
let value (f : Fennec.Fur.Form.ctx) name stored = match Fennec.Fur.Form.value f name with "" -> stored | typed -> typed
