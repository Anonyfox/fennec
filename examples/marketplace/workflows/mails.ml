(* Denhunt's emails — plain text, one function each. Every one is SENT from a workflow or a reaction, so
   it goes through the transactional outbox: written in the same commit as the change it reports, sent
   by the resident worker afterwards, never for a change that rolled back. With MAIL_URL unset (dev)
   each message is logged and lands in the dev mailbox (/_fennec/mailbox). *)

module Mail = Fennec.Mail

let board = Mail.Address.v ~name:"Denhunt" "dens@denhunt.example"

let send m = match Mail.send m with Ok () -> () | Error e -> prerr_endline ("mail: " ^ Mail.string_of_error e)

let to_ ?name address = [ Mail.Address.v ?name address ]

(* links in an email point at the endpoint's real address (the dev port under `fennec dev`) *)
let job_url (l : Listing.t) = Paw.Url.absolute ("/job/" ^ l.slug)
let manage_url (l : Listing.t) = Paw.Url.absolute ("/listings/" ^ l.id)

let contact_of (l : Listing.t) = match Org.find_one Org.([%q id = l.org]) with Some o -> o.contact | None -> ""

let to_employer (l : Listing.t) ~subject ~body =
  match contact_of l with "" -> () | contact -> send (Mail.make ~from:board ~to_:(to_ contact) ~subject ~text:body ())

let application_received (l : Listing.t) (a : Application.t) =
  to_employer l
    ~subject:(Printf.sprintf "New application: %s" l.title)
    ~body:
      (Printf.sprintf
         "%s applied for “%s”.\n\n%s\n\nTheir CV (%s) and note are waiting on the listing:\n%s\n\n— Denhunt\n"
         a.name l.title
         (if a.note = "" then "(no note)" else "Their note:\n\n  " ^ a.note)
         a.cv_name (manage_url l))

let approved (l : Listing.t) =
  to_employer l
    ~subject:(Printf.sprintf "“%s” is live" l.title)
    ~body:
      (Printf.sprintf
         "Good news — a moderator approved “%s”. It is live for 30 days:\n%s\n\nWe'll write 3 days before it expires so you can renew it.\n\n— Denhunt\n"
         l.title (job_url l))

let rejected (l : Listing.t) =
  to_employer l
    ~subject:(Printf.sprintf "“%s” needs changes" l.title)
    ~body:
      (Printf.sprintf
         "A moderator sent “%s” back. Their reason:\n\n  %s\n\nEdit it and submit again:\n%s\n\n— Denhunt\n"
         l.title l.reason (manage_url l))

let taken_down (l : Listing.t) =
  to_employer l
    ~subject:(Printf.sprintf "“%s” was taken down" l.title)
    ~body:
      (Printf.sprintf
         "After a report, a moderator took “%s” off the board. Their reason:\n\n  %s\n\nYou can edit it and submit it again:\n%s\n\n— Denhunt\n"
         l.title l.reason (manage_url l))

let renew_reminder (l : Listing.t) =
  to_employer l
    ~subject:(Printf.sprintf "“%s” expires in 3 days" l.title)
    ~body:
      (Printf.sprintf
         "“%s” has been live for 27 days and comes off the board in 3. Still hiring? Renew it for another 30 days:\n%s\n\n— Denhunt\n"
         l.title (manage_url l))

let expired (l : Listing.t) =
  to_employer l
    ~subject:(Printf.sprintf "“%s” has expired" l.title)
    ~body:
      (Printf.sprintf
         "“%s” was live for 30 days and has come off the board. Renew it any time to put it back:\n%s\n\n— Denhunt\n"
         l.title (manage_url l))

(* the saved-search digest: one email a day per seeker, every search with its new dens *)
let digest ~email (groups : (string * Listing.t list) list) =
  let n = List.fold_left (fun n (_, ls) -> n + List.length ls) 0 groups in
  let section (label, ls) =
    label ^ "\n"
    ^ (ls
      |> List.map (fun (l : Listing.t) ->
             Printf.sprintf "  • %s — %s, %s\n    %s" l.title l.org_name (Listing.salary_label l) (job_url l))
      |> String.concat "\n")
  in
  send
    (Mail.make ~from:board ~to_:(to_ email)
       ~subject:(Printf.sprintf "%d new den%s for your searches" n (if n = 1 then "" else "s"))
       ~text:
         (String.concat "\n\n" (List.map section groups)
         ^ "\n\nManage your saved searches: " ^ Paw.Url.absolute "/searches" ^ "\n\n— Denhunt\n")
       ())
