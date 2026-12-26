(* What the mail looks like: open this, then /_fennec/mailbox. In production it is not there. *)
let access () = if not Fennec.is_dev then not_found ()

let get ~conn () =
  Welcome_mail.send_to (Mail.Address.v ~name:"Ada" "you@example.com") ~name:"Ada";
  Conn.text conn "sent, open /_fennec/mailbox"
