(* The Burrow Post: the magazine, which everybody reads, and the desk, where its author writes. Each has a host of its own; `fennec
   dev` gives them two ports, 9134 and 9135. *)

module Pulse = Fennec.Pulse

let common = [ Paw.Logger.make (); Paw.Security_headers.make (); Fennec.static ~name:"webroot" ~assets:Assets.lookup ]

(* The magazine is anonymous: the author's cookie may well reach it, since the domain is the same, but its pages and their sockets
   see what a stranger sees, and stay cacheable. *)
let web =
  Paw.endpoint ~name:"web" ~hosts:[ "*" ] ()
  |> Paw.pipe common
  |> Paw.use (Pulse.serve_ddp ())
  |> Fennec.apps [ Pages.Routes.press ]
  |> Fennec.anonymous

(* The gate asks for the author at every page but /login, and signs in and out. What is written is guarded once more by the methods
   themselves (web/methods/): a socket has no pages. Sessions come after the static files, so none of these carries a cookie. *)
let admin =
  Paw.endpoint ~name:"admin" ~hosts:[ "admin.localhost" ] ()
  |> Paw.pipe common
  |> Paw.pipe [ Paw.Session.make (); Paw.Csrf.make () ]
  |> Paw.use (Fennec.Accounts.gate ())
  |> Paw.use (Pulse.serve_ddp ())
  |> Fennec.apps [ Pages.Routes.desk ]

let setup () =
  if Pulse.all Article.collection = [] then List.iter (fun a -> ignore (Pulse.insert Article.collection a)) Seed.articles;
  (* a draft is sent to nobody but an author, whatever a browser asks for *)
  Pulse.publish Article.collection ~where:(fun ~user_id -> match user_id with Some _ -> [] | None -> Article.([%q draft = false]));
  (* vera is there from the start, so that the example can be tried. An app of your own has no such account *)
  ignore (Fennec.Accounts.create_user (Fennec.Accounts.current ()) ~username:"vera" ~email:"vera@burrowpost.example" ~password:"correct-horse" ())

let () = Fennec.serve ~on_start:setup [ web; admin ]
