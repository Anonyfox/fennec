(* Fennec Supply Co. — the whole server. TWO endpoints: `web`, the storefront (anonymous-friendly, SEO'd,
   zero JS), and `admin`, the back room behind the shopkeeper's login. Both are static, server-rendered
   apps; everything that changes data is a plain POST into a workflow.

   `fennec dev` discovers THIS file because it calls Fennec.serve. In dev each endpoint gets its own port
   (web → 9134, admin → 9135); in production they are told apart by Host. *)

module Pulse = Fennec_pulse_app
module Conn = Paw.Conn
module Accounts = Fennec.Accounts

let common =
  [ Paw.Logger.make ();
    Paw.Security_headers.make ();
    Fennec.static ~name:"webroot" ~assets:Assets.lookup;
    (* after static: an image or a stylesheet never carries a session cookie *)
    Paw.Session.make ();
    Paw.Csrf.make () ]

let int_param c name ~default = Option.value (Option.bind (Conn.body_param c name) int_of_string_opt) ~default

(* ── the pack (cart): three POSTs over the session — they work with JavaScript off ─────────────────── *)

let known slug = Product.find_one Product.([%q slug = slug]) <> None

(* add to the pack, then back to the product with the "in your pack" notice (303: POST → GET) *)
let pack_add c =
  match Conn.body_param c "slug" with
  | Some slug when known slug ->
    let c = Pack.save (Pack.add slug (max 1 (int_param c "qty" ~default:1)) (Pack.of_conn c)) c in
    Conn.redirect ~status:303 c ("/gear/" ^ slug ^ "?added=1")
  | _ -> Conn.redirect ~status:303 c "/cart"

(* set a line to an exact quantity (0 removes it) *)
let pack_set c =
  match Conn.body_param c "slug" with
  | Some slug -> Conn.redirect ~status:303 (Pack.save (Pack.set slug (int_param c "qty" ~default:0) (Pack.of_conn c)) c) "/cart"
  | None -> Conn.redirect ~status:303 c "/cart"

(* ── the storefront ──────────────────────────────────────────────────────────────────────────────── *)

let web =
  Paw.endpoint ~name:"web" ~hosts:[ "*" ] ()
  |> Paw.pipe common
  |> Paw.post "/cart/add" pack_add
  |> Paw.post "/cart/set" pack_set
  |> Paw.form "/checkout" Fsc_handlers.Checkout.serve
  (* buyer accounts are optional: an account only gathers the orders under /account *)
  |> Paw.form "/signup" Fsc_handlers.Signup.serve
  |> Paw.use (Accounts.password_login_paw ~path:"/login" ~success:"/account" ~error:"/login?error=1" ())
  |> Paw.use (Accounts.logout_paw ~path:"/logout" ~success:"/" ())
  |> Paw.app (Fur_ssr.handler ~styles:Fsc_styles.css ~mounts:[ Supply_app.Routes.mount ])

(* ── the back room ───────────────────────────────────────────────────────────────────────────────── *)

let shopkeeper = Accounts.Roles.Role.admin

let is_shopkeeper c =
  match Accounts.user_id c with
  | Some uid -> Accounts.has_role (Accounts.current ()) uid shopkeeper = Ok true
  | None -> false

(* everything but the sign-in page is the shopkeeper's *)
let shopkeeper_only : Paw.t =
 fun c -> match Conn.path c with "/login" -> c | _ when is_shopkeeper c -> c | _ -> Conn.redirect c "/login"

(* one route runs every order move: the state machine (Transitions.next) decides what is legal *)
let move_order c =
  let id = Option.value (Conn.path_param c "id") ~default:"" in
  let back q = Conn.redirect ~status:303 c ("/orders/" ^ id ^ "?" ^ q) in
  match Option.bind (Conn.body_param c "action") Transitions.action_of_slug with
  | None -> back "error=Unknown+action"
  | Some a -> (
    match Transitions.apply id a with
    | o -> back ("done=" ^ Paw.Http.percent_encode ("Now " ^ Order.status_label o.status))
    | exception Transitions.Illegal (s, _) ->
      back ("error=" ^ Paw.Http.percent_encode ("Not possible from " ^ Order.status_label s ^ " — someone got there first?")))

let restock c =
  let slug = Option.value (Conn.body_param c "slug") ~default:"" and n = int_param c "n" ~default:0 in
  match Shelf.restock (slug, n) with
  | p -> Conn.redirect ~status:303 c ("/stock?done=" ^ Paw.Http.percent_encode (Printf.sprintf "%s: %d on the shelf" p.name p.stock))
  | exception Failure _ -> Conn.redirect ~status:303 c "/stock"

let admin =
  Paw.endpoint ~name:"admin" ~hosts:[ "admin.localhost" ] ()
  |> Paw.pipe common
  |> Paw.use shopkeeper_only
  |> Paw.use (Accounts.password_login_paw ~path:"/login" ~success:"/" ~error:"/login?error=1" ())
  |> Paw.use (Accounts.logout_paw ~path:"/logout" ~success:"/login" ())
  |> Paw.post "/orders/:id/move" move_order
  |> Paw.post "/stock/restock" restock
  |> Paw.form "/products/new" Fsc_handlers.Product_editor.serve
  |> Paw.form "/products/:slug" Fsc_handlers.Product_editor.serve
  |> Paw.app (Fur_ssr.handler ~styles:Fsc_styles.css ~mounts:[ Backroom_app.Routes.mount ])

(* runs once at boot: link every workflow (so the Monday digest registers), seed the catalog on first
   boot, and — in development only — a shopkeeper to sign in with. A production shop creates its
   shopkeeper with the operator command: echo "$PW" | ./server accounts create alice --role admin *)
let setup () =
  Pulse.install ();
  Wiring.link ();
  Catalog.seed ();
  if Paw.Dev_proto.is_dev () then
    match Accounts.create_user (Accounts.current ()) ~username:"shopkeeper" ~email:"shopkeeper@fennec-supply.example"
            ~password:"open-sesame" () with
    | Ok u -> ignore (Accounts.grant_role (Accounts.current ()) u.id shopkeeper)
    | Error _ -> () (* already there *)

let () =
  Fennec.serve ~accounts:Accounts.defaults ~on_start:(fun ~sw:_ ~sleep:_ ~net:_ -> setup ()) [ web; admin ]
