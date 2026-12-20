(* Burrowbook's one email — the stale-deal nudge, plain text, SENT from the nudge's reaction (stale.ml), so
   it goes through the transactional outbox: written in the same commit as the timestamps that say it was
   sent, delivered by the resident worker afterwards. With MAIL_URL unset (dev) it lands in the dev
   mailbox (/_fennec/mailbox). *)

module Mail = Fennec.Mail

let from = Mail.Address.v ~name:"Burrowbook" "book@burrowbook.example"

let send m = match Mail.send m with Ok () -> () | Error e -> prerr_endline ("mail: " ^ Mail.string_of_error e)

let link path = Paw.Url.absolute path

let nudge ~to_ ~handle ~now (deals : Deal.t list) =
  let line (d : Deal.t) =
    Printf.sprintf "  • %s — %s (%s, %s coins), quiet %d days\n    %s" d.den_name d.title (Deal.stage_label d.stage)
      (Deal.coins d.value) (Deal.days_quiet ~now d) (link ("/dens/" ^ d.den))
  in
  let n = List.length deals in
  send
    (Mail.make ~from ~to_:[ Mail.Address.v ~name:handle to_ ]
       ~subject:(if n = 1 then "A deal has gone quiet" else Printf.sprintf "%d deals have gone quiet" n)
       ~text:
         (Printf.sprintf
            "Morning %s,\n\nNobody has touched %s in two weeks:\n\n%s\n\nA note or a stage move counts as a touch — this mail won't come again for a deal until it goes quiet again.\n\nYour stale deals:\n%s\n\n— Burrowbook\n"
            handle (if n = 1 then "this deal" else "these deals") (String.concat "\n" (List.map line deals))
            (link "/deals?sort=touched"))
       ())
