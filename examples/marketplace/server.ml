(* Denhunt — the whole server. TWO endpoints: `web`, the board (public pages, the seeker's and the
   employer's), and `admin`, the moderators' desk. Both are static, server-rendered apps; everything that
   changes data is a plain POST into a workflow, and every page and button that is not public says itself who may,
   by the ONE policy (workflows/access.ml).

   Four stand before it: a guest browses and reports, a seeker applies and saves searches, an employer has their own dens and the
   CVs that were sent for them, and a moderator has the desk. `fennec routes` says who may open what, and the http suites prove it. *)

(* the form that posts a den changes one too *)
let web = Fennec.endpoint "web" ~also:[ ("/listings/:id/edit", "/post") ] [ Routes.board ]
let admin = Fennec.endpoint "admin" ~hosts:[ "admin.localhost" ] [ Routes.moderation ]

(* In development there is a board to look at (seed/demo.ml). In production it starts empty, and whoever runs it makes the first moderator on
   the machine: echo "$PW" | ./server accounts create warden --role moderator *)
let () = Fennec.serve [ web; admin ]
