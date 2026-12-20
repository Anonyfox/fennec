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
   exists. Every write goes through the workflows (workflows/), which re-check the role on the server.

   `fennec dev` discovers THIS file because it calls Fennec.serve. *)

module Pulse = Fennec_pulse_app
module Conn = Paw.Conn
module Accounts = Fennec.Accounts

let uid c = Option.value (Accounts.user_id c) ~default:""

(* every page but the way in needs a signed-in person *)
let signed_in =
  let guard = Accounts.require_user ~redirect:"/login" () in
  fun c -> match Conn.path c with "/login" | "/robots.txt" -> c | _ -> guard c

(* /dens/<id> and its edit page: a den this person can't see doesn't exist for them; one they can see but
   not change (a viewer) has no edit page for them *)
let not_found_page =
  Fur.to_html
    (Fur.h "main" [ Fur.class_ "notfound" ] [ Fur.h "h1" [] [ Fur.text "Not found" ]; Fur.h "p" [] [ Fur.text "Nothing here — or nothing in your patch." ]; Fur.h "a" [ Fur.attr "href" "/" ] [ Fur.text "← back to the book" ] ])

let den_guard c =
  match String.split_on_char '/' (Conn.path c) with
  | [ ""; "dens"; id ] when id <> "" -> (
    match Access.den ~uid:(uid c) id with _ -> c | exception Access.Hidden -> Conn.html ~status:404 c not_found_page)
  | [ ""; "dens"; id; "edit" ] when id <> "" -> (
    match Access.writable ~uid:(uid c) id with
    | _ -> c
    | exception Access.Hidden -> Conn.html ~status:404 c not_found_page
    | exception Access.Denied why -> Conn.text ~status:403 c why)
  | _ -> c

(* /export.csv?<the table's own query> — exactly the rows the dens table shows for that URL (filtered,
   sorted, every page), as a spreadsheet; formula-looking cells are neutralized, and the importer reads
   them back exactly *)
let export c =
  let me = uid c in
  let view = View.of_query (Conn.query_params c) in
  let dens = View.Dens.all ~me ~default:(Access.default_owner me) view (Den.where (Access.visible me)) in
  let foxes_of den = Fox.where ~sort:Fox.([%sort name asc]) Fox.([%q den = den]) in
  Paw.download ~content_type:Paw.Csv.content_type ~filename:"burrowbook-dens.csv" (Sheet.export ~foxes_of dens) c

let book =
  Paw.endpoint ~name:"book" ~hosts:[ "*" ] ()
  |> Paw.pipe [ Paw.Logger.make (); Paw.Security_headers.make (); Fennec.static ~name:"webroot" ~assets:Assets.lookup ]
  (* after static: a stylesheet never carries a session cookie *)
  |> Paw.pipe [ Paw.Session.make (); Paw.Csrf.make () ]
  |> Paw.get "/robots.txt" (fun c -> Conn.text c "User-agent: *\nDisallow: /\n")
  |> Paw.use signed_in
  |> Paw.use den_guard
  |> Paw.use (Paw.under [ "/import" ] (Accounts.require_permission Access.manage ()))
  |> Paw.use (Paw.under [ "/new" ] (Accounts.require_permission Access.write ()))
  |> Paw.use (Paw.under [ "/import" ] (Paw.Body_limit.make ~max_bytes:(Sheet.max_bytes + (512 * 1024)) ()))
  |> Paw.use (Pulse.serve_ddp ())
  |> Paw.get "/export.csv" export
  |> Paw.form "/new" Bb_handlers.Den_new.serve
  |> Paw.form "/dens/:den/edit" Bb_handlers.Den_edit.serve
  |> Paw.form "/import" Bb_handlers.Import_upload.serve
  |> Paw.form "/import/:batch" Bb_handlers.Import_review.serve
  |> Paw.use (Accounts.password_login_paw ~path:"/login" ~success:"/" ~error:"/login?error=1" ())
  |> Paw.use (Accounts.logout_paw ~path:"/logout" ~success:"/login" ())
  |> Paw.app (Fur_ssr.handler ~styles:Bb_styles.css ~mounts:[ Porch_app.Routes.mount; Book_app.Routes.mount ])

(* ── the reads: each one carries exactly the rows its subscriber may see ──────────────────────────── *)

let me = function Some u -> u | None -> ""
let den_param = function Bson.String d :: _ -> d | _ -> ""

(* the dens a person may read, as ids — what a per-den publication is scoped by *)
let visible_ids uid = List.map (fun (d : Den.t) -> Bson.String d.id) (Den.where (Access.visible uid))
let among ids = [ Filter.raw (Bson.doc [ ("den", Bson.doc [ ("$in", Bson.array ids) ]) ]) ]

(* one den's own data, if this person may read that den *)
let of_den f ~user_id params =
  let u = me user_id and d = den_param params in
  match Access.den ~uid:u d with _ -> f d | exception Access.Hidden -> Access.nothing

let publications () =
  Pulse.publish Den.collection ~name:"book.dens" ~where:(fun ~user_id _ -> Access.visible (me user_id));
  Pulse.publish Deal.collection ~name:"book.deals" ~where:(fun ~user_id _ ->
      let u = me user_id in
      if Access.can u Access.read_all then [] else if Access.can u Access.read then Deal.([%q owner = u]) else Access.nothing);
  Pulse.publish Staff.collection ~name:"book.staff" ~sort:Staff.([%sort handle asc]) ~where:(fun ~user_id _ ->
      if Access.can (me user_id) Access.read then [] else Access.nothing);
  Pulse.publish Fox.collection ~name:"book.foxes" ~where:(fun ~user_id _ ->
      let u = me user_id in
      if Access.can u Access.read_all then [] else if Access.can u Access.read then Fox.([%q owner = u]) else Access.nothing);
  Pulse.publish Fox.collection ~name:"den.foxes" ~where:(of_den (fun d -> Fox.([%q den = d])));
  Pulse.publish Entry.collection ~name:"den.timeline" ~sort:Entry.([%sort at desc]) ~limit:(fun _ -> 200)
    ~where:(of_den (fun d -> Entry.([%q den = d])));
  (* the week's activity across the dens this person reads — the dashboard's bars *)
  Pulse.publish Entry.collection ~name:"book.activity" ~where:(fun ~user_id _ ->
      let u = me user_id in
      let since = Pulse.Schedule.now () -. (7. *. Deal.day) in
      let recent = Entry.([%q at > since]) in
      if Access.can u Access.read_all then recent else if Access.can u Access.read then recent @ among (visible_ids u) else Access.nothing)

(* runs once at boot: link every workflow (the timeline's reactions, the morning nudge), the reads —
   and, in development only, the demo book (seed/demo.ml) *)
let setup () =
  Pulse.install ();
  Wiring.link ();
  publications ();
  if Paw.Dev_proto.is_dev () then Demo.seed ()

let () = Fennec.serve ~accounts:Access.accounts ~on_start:(fun ~sw:_ ~sleep:_ ~net:_ -> setup ()) [ book ]
