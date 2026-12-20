(* The moves every suite makes, the way a browser makes them — [submit] (Fennec_hunt.Http) GETs the page
   and posts its form with the page's CSRF token. The cookie jar is per check, so every step of one check
   shares one session. *)
open Fennec_hunt.Http

(* the demo staff (seed/demo.ml), all with the one dev password *)
let sign_in who = submit "/login" [ ("login", who); ("password", "open-sesame") ] ~expect:[ status 302; header_is "location" "/" ]

(* a den's id, as the manager's dens table links it *)
let den_id name =
  get "/dens" ~query:[ ("owner", "all"); ("q", name) ] ~expect:[ status 200 ];
  let body = response_body () and key = {|href="/dens/|} in
  match index_of body key with
  | Some i ->
    let start = i + String.length key in
    String.sub body start (String.index_from body start '"' - start)
  | None -> failwith ("no den called " ^ name)
