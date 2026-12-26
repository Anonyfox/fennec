(* The Burrow Post: the magazine, which everybody reads, and the desk, where its author writes. Each has a host of its own; `fennec
   dev` gives them two ports, 9134 and 9135. *)

(* The magazine is anonymous: the author's cookie may well reach it, since the domain is the same, but its pages and their sockets
   see what a stranger sees, and stay cacheable. *)
let web = Fennec.endpoint "web" [ Routes.press ] |> Fennec.anonymous

(* Who may open the desk is said in its layout, and its socket is closed with it. What is written is guarded once more by the methods
   themselves (web/methods/). *)
let admin = Fennec.endpoint "admin" ~hosts:[ "admin.localhost" ] [ Routes.desk ]

let () = Fennec.serve [ web; admin ]
