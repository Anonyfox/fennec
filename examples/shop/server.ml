(* Fennec Supply Co. — the whole server. TWO endpoints: `web`, the storefront (anonymous-friendly, SEO'd,
   zero JS), and `admin`, the back room behind the shopkeeper's login. Both are static, server-rendered
   apps; everything that changes data is a plain POST into a workflow. In development each
   has a port of its own, in production the host tells them apart. *)

module Accounts = Fennec.Accounts

let common =
  [ Paw.Logger.make ();
    Paw.Security_headers.make ();
    Fennec.static ~name:"webroot" ~assets:Assets.lookup;
    (* after static: an image or a stylesheet never carries a session cookie *)
    Paw.Session.make ();
    Paw.Csrf.make () ]

(* ── the storefront ──────────────────────────────────────────────────────────────────────────────── *)

let web =
  Paw.endpoint ~name:"web" ~hosts:[ "*" ] ()
  |> Paw.pipe common
  (* buyer accounts are optional: an account only gathers the orders under /account *)
  |> Paw.use (Accounts.sign_in_routes ~home:"/account" ~after_logout:"/" ())
  |> Fennec.apps [ Pages.Routes.supply ]

(* ── the back room ───────────────────────────────────────────────────────────────────────────────── *)

let shopkeeper = Accounts.Roles.Role.admin

let admin =
  Paw.endpoint ~name:"admin" ~hosts:[ "admin.localhost" ] ()
  |> Paw.pipe common
  (* everything but the sign-in page is the shopkeeper's *)
  |> Paw.use (Accounts.gate ~role:shopkeeper ())
  |> Fennec.apps [ Pages.Routes.backroom ]

(* runs once at boot: link every workflow (so the Monday digest registers), seed the catalog on first
   boot, and — in development only — a shopkeeper to sign in with. A production shop creates its
   shopkeeper with the operator command: echo "$PW" | ./server accounts create alice --role admin *)
let setup () =
  Catalog.seed ();
  if Fennec.is_dev then
    match Accounts.create_user (Accounts.current ()) ~username:"shopkeeper" ~email:"shopkeeper@fennec-supply.example"
            ~password:"open-sesame" () with
    | Ok u -> ignore (Accounts.grant_role (Accounts.current ()) u.id shopkeeper)
    | Error _ -> () (* already there *)

let () =
  Fennec.serve ~on_start:setup [ web; admin ]
