(* Posting a form the way a browser does: GET the page first (which starts the session and mints the
   CSRF token), lift the token out of its hidden field, then POST with it. The cookie jar is per check, so
   every step of one check shares the session. *)
open Fennec_hunt.Http

let token_of body =
  let key = {|name="_csrf_token" value="|} in
  let n = String.length body and k = String.length key in
  let rec find i = if i + k > n then failwith "no _csrf_token on the page" else if String.sub body i k = key then i + k else find (i + 1) in
  let start = find 0 in
  String.sub body start (String.index_from body start '"' - start)

(* GET [page], then POST [fields] (plus its token) to [action] — [action] defaults to [page] *)
let submit ?endpoint ?action ?(expect = []) page fields =
  get ?endpoint page ~expect:[ status 200 ];
  let token = token_of (response_body ()) in
  post ?endpoint (Option.value action ~default:page) ~form:(("_csrf_token", token) :: fields) ~expect

let add_to_pack ?(qty = 1) slug =
  submit ("/gear/" ^ slug) ~action:"/cart/add" [ ("slug", slug); ("qty", string_of_int qty) ]
    ~expect:[ status 303; header_contains "location" ("/gear/" ^ slug ^ "?added=1") ]

let buyer email =
  [ ("email", email); ("name", "Rumi Fennec"); ("address", "3 Burrow Lane"); ("postcode", "84100");
    ("city", "Dune Town"); ("country", "Sahara") ]

(* the framework's dev mailbox doubles as the test oracle: every mail this instance DELIVERED (the outbox
   worker sends a workflow's mail within a second, hence [eventually]) *)
let mailed fragments =
  eventually (fun () ->
      get "/_fennec/mailbox/messages.json" ~expect:(status 200 :: List.map body_contains fragments))
