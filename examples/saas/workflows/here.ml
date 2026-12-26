(* Of the request that is answered: who asks, and which pack its address names. The guard has shown already that they belong to it. *)
module Accounts = Fennec.Accounts

let pack_id () = Option.value (Fur.param "pack") ~default:""
let pack () = Packs.get (pack_id ())
let role () = Scoped.role ~uid:(Accounts.signed_in ()) (pack_id ())
let alpha () = role () = Some Mate.Alpha
