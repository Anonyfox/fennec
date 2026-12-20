(* The request a handler page is rendering, read the server way: who is asking, in which role, and the
   den or batch the URL names. *)
module Accounts = Fennec.Accounts

let staff () = Access.staff (Accounts.signed_in ())
let role () = Option.map (fun (s : Staff.t) -> s.role) (staff ())
let handle () = match staff () with Some s -> s.handle | None -> ""
let param k = Option.value (Fur.param k) ~default:""

