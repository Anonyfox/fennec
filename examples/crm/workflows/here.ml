(* Of the request that is answered: who asks, and in which role. *)
module Accounts = Fennec.Accounts

let staff () = Access.staff (Accounts.signed_in ())
let role () = Option.map (fun (s : Staff.t) -> s.role) (staff ())
