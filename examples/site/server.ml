(* The site: `main`, which everybody sees, and `admin`, on a host of its own and behind a password. `fennec dev` gives each a port. *)

module Accounts = Fennec.Accounts
module Conn = Paw.Conn
module Pulse = Fennec.Pulse

(* a paw of one's own is a function: this one signs every answer *)
let powered_by conn = Conn.before_send conn (fun answer -> { answer with Paw.Http.headers = ("X-Powered-By", "fennec") :: answer.Paw.Http.headers })

let common =
  [ Paw.Logger.make (); Paw.Security_headers.make (); powered_by; Fennec.static ~name:"webroot" ~assets:Assets.lookup ]

(* the site can be installed, and opens without a network: the worker keeps these files, and gets all of them anew with a release *)
let pwa = Fennec.Pwa.v "Fennec Site" ~theme_color:"#0f172a" ~icons:[ Fennec.Pwa.icon ~sizes:"512x512" "/icon-512.png" ]

let main =
  Paw.endpoint ~name:"main" ~hosts:[ "*" ] ()
  |> Paw.use (Fennec.Pwa.paw pwa ~assets:Assets.lookup ~precache:[ "/_apps/main/main.js"; "/_apps/main/main.css" ])
  |> Paw.use (Pulse.serve_ddp ())
  |> Paw.pipe common
  |> Paw.pipe [ Paw.Session.make (); Paw.Csrf.make () ]
  |> Paw.use (Accounts.sign_in_routes ~home:"/me" ~after_logout:"/" ())
  (* a page has the address of its file, and may have others *)
  |> Paw.form "/hi/:name" Pages.Main.Greet.serve
  (* what the mail looks like: open this, then /_fennec/mailbox *)
  |> Fennec.dev_only
       (Paw.get "/dev/send-test-mail" (fun conn ->
            Welcoming.welcome ~name:"Ada" ~address:"you@example.com";
            Paw.text "sent — open /_fennec/mailbox" conn))
  |> Fennec.apps ~head:(Fennec.Pwa.head_html pwa) [ Pages.Routes.main ]

let admin =
  Paw.endpoint ~name:"admin" ~hosts:[ "admin.localhost" ] ()
  |> Paw.pipe common
  |> Fennec.apps [ Pages.Routes.admin ]
  (* asked once there is an answer to give, so what is not there is a 404 and no question for a password *)
  |> Paw.use_matched (Paw.Basic_auth.make ~username:"admin" ~password:"admin" ~realm:"Admin" ())

let setup () =
  Pulse.seed Task.collection
    [ { Task.id = ""; title = "Buy milk"; body = "" }; { Task.id = ""; title = "Walk the dog"; body = "" } ];
  Pulse.publish Task.collection ~fields:Task.line;
  if Pulse.all Ticket.collection = [] then List.iter (fun subject -> ignore (Tickets.open_ticket subject)) [ "Printer on fire"; "Coffee machine down" ];
  Pulse.publish Ticket.collection;
  Pulse.publish Ticket_event.collection;
  (* alice is there from the start, so that the example can be tried. An app of your own has no such account *)
  ignore (Accounts.create_user (Accounts.current ()) ~username:"alice" ~email:"alice@example.com" ~password:"correct-horse" ())

let () = Fennec.serve ~on_start:setup [ main; admin ]
