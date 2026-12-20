(* The moves every suite makes, the way a browser makes them. Posting a form: GET the page first (which
   starts the session and mints the CSRF token), lift the token out of its hidden field, then POST with
   it. The cookie jar is per check, so every step of one check shares the session — and, on localhost,
   the session is shared by both endpoints (the board and the desk), like one browser. *)
open Fennec_hunt.Http

(* a path as a [next] value carries it: percent-encoded slashes *)
let enc p = String.concat "%2F" (String.split_on_char '/' p)

let index_of ?(from = 0) body key =
  let n = String.length body and k = String.length key in
  let rec find i = if i + k > n then None else if String.sub body i k = key then Some i else find (i + 1) in
  find from

let token_of body =
  let key = {|name="_csrf_token" value="|} in
  match index_of body key with
  | Some i -> let start = i + String.length key in String.sub body start (String.index_from body start '"' - start)
  | None -> failwith "no _csrf_token on the page"

(* every value of [attr="…"] after [prefix] in [body], in order: hrefs, data-* ids … *)
let all_after body prefix =
  let rec go from acc =
    match index_of ~from body prefix with
    | None -> List.rev acc
    | Some i ->
      let start = i + String.length prefix in
      let stop = String.index_from body start '"' in
      go stop (String.sub body start (stop - start) :: acc)
  in
  go 0 []

(* GET [page], then POST [fields] (plus its token) to [action] (default: the page) — urlencoded, or
   multipart when [files] are attached *)
let submit ?endpoint ?action ?(files = []) ?(expect = []) page fields =
  get ?endpoint page ~expect:[ status 200 ];
  let token = token_of (response_body ()) in
  let action = Option.value action ~default:page in
  match files with
  | [] -> post ?endpoint action ~form:(("_csrf_token", token) :: fields) ~expect
  | files ->
    post ?endpoint action ~multipart:(field "_csrf_token" token :: List.map (fun (k, v) -> field k v) fields @ files) ~expect

(* the dev boot's accounts (seed/demo.ml) — one sign-in per check: the login throttle bites tests too *)
let sign_in ?(endpoint = "web") ?(next = "") ?(password = "open-sesame") who =
  let page = if next = "" then "/login" else "/login?next=" ^ next in
  submit ~endpoint page ~action:"/login" (("login", who) :: ("password", password) :: (if next = "" then [] else [ ("next", next) ]))
    ~expect:[ status 302 ]

(* a fresh employer of our own (joining signs in — no login throttle spent) *)
let join_employer ~email ~org =
  submit "/join?as=employer" ~action:"/join"
    [ ("kind", "employer"); ("email", email); ("password", "dune-test-pass"); ("org_name", org) ]
    ~expect:[ status 302; header_is "location" "/dashboard" ]

let join_seeker ~email =
  submit "/join" ~action:"/join" [ ("kind", "seeker"); ("email", email); ("password", "dune-test-pass"); ("org_name", "") ]
    ~expect:[ status 302; header_is "location" "/search" ]

(* the live dens' slugs on [page], in page order *)
let slugs page = get page ~expect:[ status 200 ]; List.sort_uniq compare (all_after (response_body ()) {|href="/job/|})

(* an Oasis Works den (the seeded employer we can sign in as) *)
let oasis_den () = List.hd (slugs "/orgs/oasis-works")

let den ~title =
  [ ("title", title); ("summary", "Guard the wells by night."); ("description", "Lantern provided.\nDusk to dawn.");
    ("region", "oasis"); ("den_type", "contract"); ("salary_min", "30000"); ("salary_max", "36000") ]

(* post a den as the signed-in employer; its manage path (/listings/<id>) *)
let post_den ?(intent = "submit") title =
  submit "/post" (("intent", intent) :: den ~title) ~expect:[ status 302; header_contains "location" "/listings/" ];
  let loc = header "location" in
  String.sub loc 0 (String.index loc '?')

(* the framework's dev mailbox doubles as the oracle: every mail this instance delivered (the outbox
   worker sends a workflow's mail within a second, hence [eventually]) *)
let mailed fragments = eventually (fun () -> get "/_fennec/mailbox/messages.json" ~expect:(status 200 :: List.map body_contains fragments))

let pdf = "%PDF-1.7\n1 0 obj << /Type /Catalog >> endobj\nRumi — den keeper, six seasons.\n%%EOF\n"

(* a den's public slug, read off its manage page (signed in as its employer) *)
let slug_of manage = get manage ~expect:[ status 200 ]; List.hd (all_after (response_body ()) {|href="/job/|})

(* the id part of a manage path /listings/<id> *)
let id_of manage = String.sub manage 10 (String.length manage - 10)
