(* The shop's accounts setup, declared once: the server and the console both boot with it. [mail] is who the account mails are
   from: the link for a forgotten password goes out through the same outbox as the order mails. *)
module Accounts = Fennec.Accounts

let () =
  Accounts.declare
    { Accounts.defaults with
      mail = Some (Accounts.Mailer.default ~from:Layout.from ()) }
