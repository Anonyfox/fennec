(* Packboard's emails — plain text, one function each, every one SENT from a workflow's reaction, so it
   goes through the transactional outbox: written in the same commit as the change it reports, sent by the
   resident worker afterwards, never for a change that rolled back. With MAIL_URL unset (dev) each lands
   in the dev mailbox (/_fennec/mailbox). Links point at the APP endpoint (the tool), wherever it runs. *)

module Mail = Fennec.Mail

let from = Mail.Address.v ~name:"Packboard" "crew@packboard.example"

let send m = match Mail.send m with Ok () -> () | Error e -> prerr_endline ("mail: " ^ Mail.string_of_error e)

let app path = Paw.Url.absolute ~endpoint:"app" path

let invite_url token = app ("/invite/" ^ token)

let invite ~pack ~by ~(role : Mate.role) ~to_ ~token =
  send
    (Mail.make ~from ~to_:[ Mail.Address.v to_ ] ~subject:(Printf.sprintf "%s invited you to %s on Packboard" by pack)
       ~text:
         (Printf.sprintf
            "%s invited you to join %s on Packboard as a %s — %s.\n\nJoin the pack:\n%s\n\nThe link works once and for 7 days. If you weren't expecting this, ignore it.\n\n— Packboard\n"
            by pack (String.lowercase_ascii (Mate.role_label role)) (Mate.role_blurb role) (invite_url token))
       ())

(* the Monday digest for one member: what moved in their pack last week, and what's due *)
let digest ~(pack : Pack.t) ~to_ ~handle ~(news : string list) ~(due : string list) =
  let section title = function [] -> "" | lines -> title ^ "\n" ^ String.concat "\n" (List.map (fun l -> "  • " ^ l) lines) ^ "\n\n" in
  send
    (Mail.make ~from ~to_:[ Mail.Address.v ~name:handle to_ ] ~subject:(Printf.sprintf "%s — your Monday digest" pack.name)
       ~text:
         (Printf.sprintf "Morning %s,\n\n%s%sOpen the pack:\n%s\n\nDon't want these? Switch them off on your profile: %s\n\n— Packboard\n"
            handle
            (section "What moved last week" news)
            (section "Due this week" due)
            (app ("/p/" ^ pack.id)) (app "/me"))
       ())
