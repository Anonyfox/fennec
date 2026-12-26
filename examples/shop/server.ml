(* Fennec Supply Co. — the whole server. TWO endpoints: `web`, the storefront (anonymous-friendly, SEO'd,
   zero JS), and `admin`, the back room behind the shopkeeper's login. Both are static, server-rendered
   apps; everything that changes data is a plain POST into a workflow. In development each
   has a port of its own, in production the host tells them apart. *)

module Accounts = Fennec.Accounts

(* buyer accounts are optional: an account only gathers the orders under /account *)
let web = Fennec.endpoint "web" [ Routes.supply ]
let admin = Fennec.endpoint "admin" ~hosts:[ "admin.localhost" ] [ Routes.backroom ]

(* runs once at boot: link every workflow (so the Monday digest registers), seed the catalog on first
   boot, and — in development only — a shopkeeper to sign in with. A production shop creates its
   shopkeeper with the operator command: echo "$PW" | ./server accounts create alice --role admin *)
let setup () =
  Catalog.seed ();
  if Fennec.is_dev then
    match Accounts.create_user (Accounts.current ()) ~username:"shopkeeper" ~email:"shopkeeper@fennec-supply.example"
            ~password:"open-sesame" () with
    | Ok u -> ignore (Accounts.grant_role (Accounts.current ()) u.id Accounts.Roles.Role.admin)
    | Error _ -> () (* already there *)

let () =
  Fennec.serve ~on_start:setup [ web; admin ]
