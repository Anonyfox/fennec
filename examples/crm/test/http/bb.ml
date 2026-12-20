(* The moves every suite makes, the way a browser makes them. Posting a form: GET the page first (which
   starts the session and mints the CSRF token), lift the token out of its hidden field, then POST with
   it. The cookie jar is per check, so every step of one check shares one session. *)
open Fennec_hunt.Http

let index_of ?(from = 0) body key =
  let n = String.length body and k = String.length key in
  let rec find i = if i + k > n then None else if String.sub body i k = key then Some i else find (i + 1) in
  find from

let token_of body =
  let key = {|name="_csrf_token" value="|} in
  match index_of body key with
  | Some i -> let start = i + String.length key in String.sub body start (String.index_from body start '"' - start)
  | None -> failwith "no _csrf_token on the page"

(* the token a page mints — for a form posted by hand (a multipart upload) *)
let token page = get page ~expect:[ status 200 ]; token_of (response_body ())

(* the demo staff (seed/demo.ml). The login throttle (5 attempts / 10 s per IP) bites tests too, and a
   throttled attempt looks exactly like a wrong password — with the seed's known password, a bounce to
   [?error=1] IS the throttle: wait for a token, as a person would *)
let sign_in who =
  let rec go tries =
    let t = token "/login" in
    post "/login" ~form:[ ("_csrf_token", t); ("login", who); ("password", "open-sesame") ] ~expect:[ status 302 ];
    if index_of (header "location") "error=1" <> None then
      if tries = 0 then failwith ("signing in as " ^ who ^ " kept bouncing — throttled for good?")
      else (Unix.sleepf 2.1; go (tries - 1))
  in
  go 5

(* a den's id, as the manager's dens table links it *)
let den_id name =
  get "/dens" ~query:[ ("owner", "all"); ("q", name) ] ~expect:[ status 200 ];
  let body = response_body () and key = {|href="/dens/|} in
  match index_of body key with
  | Some i ->
    let start = i + String.length key in
    String.sub body start (String.index_from body start '"' - start)
  | None -> failwith ("no den called " ^ name)
