(* The request a handler page is rendering, read the server way: who is asking, and which pack the URL
   names (the tenancy guard has already proven they belong to it). *)
module Accounts = Fennec.Accounts

let conn () = Paw.Conn.current ()
let uid () = Option.value (Option.bind (conn ()) Accounts.user_id) ~default:""
let pack_id () = Option.value (Fur.param "pack") ~default:""
let pack () = Packs.get (pack_id ())
let role () = Scoped.role ~uid:(uid ()) (pack_id ())
let alpha () = role () = Some Mate.Alpha
let enc = Paw.Http.percent_encode

(* the value an input shows: what was just typed (a re-render after an error), else the stored value *)
let value (f : Fennec.Fur.Form.ctx) name stored = match Fennec.Fur.Form.value f name with "" -> stored | typed -> typed
