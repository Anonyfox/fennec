(* Fennec Supply Co. — the whole server. TWO endpoints: `web`, the storefront (anonymous-friendly, SEO'd,
   zero JS), and `admin`, the back room behind the shopkeeper's login. Both are static, server-rendered
   apps; everything that changes data is a plain POST into a workflow. In development each
   has a port of its own, in production the host tells them apart. *)

(* buyer accounts are optional: an account only gathers the orders under /account *)
let web = Fennec.endpoint "web" [ Routes.supply ]
let admin = Fennec.endpoint "admin" ~hosts:[ "admin.localhost" ] [ Routes.backroom ]

let () = Fennec.serve [ web; admin ]
