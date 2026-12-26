(* Burrowbook — the whole server: one endpoint, a staff of three roles, and the book.

     route                                   guest      viewer       rep              manager
     /login                                   ✓          ✓            ✓                ✓
     /  /dens  /deals  /board                 → sign in  all (read)   their own patch  all
     /dens/<id>                               → sign in  ✓ (read)     theirs, else 404 ✓
     /new  /dens/<id>/edit                    → sign in  refused      their own        ✓
     /import  /import/<batch>                 → sign in  403          403              ✓
     /export.csv?<view>                       → sign in  the view's rows, as the table shows them

   A den someone can't see is a 404 everywhere — the page, the publications (which carry only the
   rows a person may read) and the methods ("Not found") — never "forbidden", which would confirm it
   exists. Every write goes through the workflows (workflows/), which re-check the role on the server. *)

module Pulse = Fennec.Pulse
module Accounts = Fennec.Accounts

let book =
  Paw.endpoint ~name:"book" ~hosts:[ "*" ] ()
  |> Paw.pipe [ Paw.Logger.make (); Paw.Security_headers.make (); Fennec.static ~name:"webroot" ~assets:Assets.lookup ]
  (* after static: a stylesheet never carries a session cookie *)
  |> Paw.pipe [ Paw.Session.make (); Paw.Csrf.make () ]
  |> Paw.use (Accounts.sign_in_routes ())
  |> Paw.use (Pulse.serve_ddp ())
  |> Fennec.apps [ Pages.Routes.porch; Pages.Routes.book ]

(* runs once at boot: link every workflow (the timeline's reactions, the morning nudge) and,
   in development only, the demo book (seed/demo.ml) *)
let setup () =
  if Fennec.is_dev then Demo.seed ()

let () = Fennec.serve ~on_start:setup [ book ]
