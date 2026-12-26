(* The site: `main`, which everybody sees, and `admin`, on a host of its own and behind a password. `fennec dev` gives each a port. *)

module Accounts = Fennec.Accounts
module Conn = Paw.Conn
module Pulse = Fennec.Pulse

(* a paw of one's own is a function: this one signs every answer *)
let powered_by conn = Conn.before_send conn (fun answer -> { answer with Paw.Http.headers = ("X-Powered-By", "fennec") :: answer.Paw.Http.headers })

(* the site can be installed, and opens without a network *)
let pwa = Fennec.Pwa.v "Fennec Site" ~theme_color:"#0f172a" ~icons:[ Fennec.Pwa.icon ~sizes:"512x512" "/icon-512.png" ]

(* a page has the address of its file, and may have others *)
let main = Fennec.endpoint "main" ~pwa ~around:[ powered_by ] ~also:[ ("/hi/:name", "/greet") ] [ Routes.main ]

let admin =
  Fennec.endpoint "admin" ~hosts:[ "admin.localhost" ] ~around:[ powered_by ] [ Routes.admin ]
  (* asked once there is an answer to give, so what is not there is a 404 and no question for a password *)
  |> Paw.use_matched (Paw.Basic_auth.make ~username:"admin" ~password:"admin" ~realm:"Admin" ())

let setup () =
  Pulse.seed Task.collection
    [ { Task.id = ""; title = "Buy milk"; body = "" }; { Task.id = ""; title = "Walk the dog"; body = "" } ];
  if Pulse.all Ticket.collection = [] then List.iter (fun subject -> ignore (Tickets.open_ticket subject)) [ "Printer on fire"; "Coffee machine down" ];
  (* alice is there from the start, so that the example can be tried. An app of your own has no such account *)
  ignore (Accounts.create_user (Accounts.current ()) ~username:"alice" ~email:"alice@example.com" ~password:"correct-horse" ())

let () = Fennec.serve ~on_start:setup [ main; admin ]
