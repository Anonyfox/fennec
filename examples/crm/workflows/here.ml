(* Of the request that is answered: who asks, in which role, and the den or batch that its address names. *)
module Accounts = Fennec.Accounts

let staff () = Access.staff (Accounts.signed_in ())
let role () = Option.map (fun (s : Staff.t) -> s.role) (staff ())
let param k = Option.value (Fur.param k) ~default:""
