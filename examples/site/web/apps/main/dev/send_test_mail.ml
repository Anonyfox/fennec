(* What the mail looks like: open this, then /_fennec/mailbox. In production it is not there. *)
let access () = if not Fennec.is_dev then not_found ()

let get ~conn () =
  Welcoming.welcome ~name:"Ada" ~address:"you@example.com";
  Conn.text conn "sent, open /_fennec/mailbox"
