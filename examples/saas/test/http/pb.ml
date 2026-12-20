(* The moves every suite makes, the way a browser makes them — on the APP endpoint (the product; the
   web endpoint is the marketing face). Posting a form: GET the page first (which starts the session
   and mints the CSRF token), lift the token out of its hidden field, then POST with it. The cookie jar
   is per check, so every step of one check shares one session. *)
open Fennec_hunt.Http

let get ?(endpoint = "app") ?expect path = get ~endpoint ?expect path
let post ?(endpoint = "app") ?form ?expect path = post ~endpoint ?form ?expect path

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

(* GET [page], then POST [fields] (plus its token) to [action] (default: the page) *)
let submit ?action ?(expect = []) page fields =
  get page ~expect:[ status 200 ];
  let token = token_of (response_body ()) in
  post (Option.value action ~default:page) ~form:(("_csrf_token", token) :: fields) ~expect

(* the dev boot's accounts (seed/demo.ml). The login throttle (5 attempts / 10 s per IP, refilling a
   token every 2 s) bites tests too, and a throttled attempt looks exactly like a wrong password — with
   the seed's known password, a bounce to [?error=1] IS the throttle: wait for a token, as a person would *)
let sign_in ?(next = "") who =
  let page = if next = "" then "/login" else "/login?next=" ^ enc next in
  let rec go tries =
    submit page ~action:"/login" (("login", who) :: ("password", "open-sesame") :: (if next = "" then [] else [ ("next", next) ]))
      ~expect:[ status 302 ];
    if index_of (header "location") "error=1" <> None then
      if tries = 0 then failwith ("signing in as " ^ who ^ " kept bouncing — throttled for good?")
      else (Unix.sleepf 2.1; go (tries - 1))
  in
  go 6

(* sign out, the way the app's own button does (POST /logout with the token) *)
let sign_out () =
  get "/me" ~expect:[ status 200 ];
  post "/logout" ~form:[ ("_csrf_token", token_of (response_body ())) ] ~expect:[ status 302; header_is "location" "/login" ]

(* the signed-in person's first pack, as the front door sends them there *)
let my_pack () =
  get "/" ~expect:[ status 302; header_contains "location" "/p/" ];
  let loc = header "location" in
  String.sub loc 3 (String.length loc - 3)

(* Sandstone Crew's id (the seeded pack sable runs): looked up once per instance — signed in as sable,
   the first time only — and remembered *)
let crew_id = ref ""
let crew () =
  if !crew_id = "" then (sign_in "sable"; crew_id := my_pack ());
  !crew_id

(* signed in as the pack's alpha, in this check *)
let as_alpha () = let pack = crew () in sign_in "sable"; pack

(* sign up a brand-new account (signing up signs in — no login throttle spent) *)
let sign_up ?(invite = "") ~handle ~email () =
  submit (if invite = "" then "/signup" else "/signup?invite=" ^ invite) ~action:"/signup"
    [ ("handle", handle); ("email", email); ("password", "dune-test-pass"); ("invite", invite) ]
    ~expect:[ status 302 ]

(* the framework's dev mailbox is the oracle for what the app emailed (served on the primary endpoint) *)
let mailbox () = get ~endpoint:"web" "/_fennec/mailbox/messages.json" ~expect:[ status 200 ]; response_body ()

(* the newest invite link mailed to [email]: its token *)
let invite_token email =
  let box = ref "" in
  eventually (fun () ->
      box := mailbox ();
      if index_of !box email = None then failwith ("no mail to " ^ email ^ " yet"));
  (* messages are newest-first: the first link after the first mention of the address *)
  let at = Option.get (index_of !box email) in
  match index_of ~from:at !box "/invite/" with
  | None -> failwith "no invite link in the mail"
  | Some i ->
    let start = i + String.length "/invite/" in
    let ok c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') || c = '_' || c = '-' in
    let rec stop j = if j < String.length !box && ok !box.[j] then stop (j + 1) else j in
    String.sub !box start (stop start - start)
