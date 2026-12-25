(* The shop's moves, the way a browser makes them — [submit] (Hunt.Http) GETs the page and posts
   its form with the page's CSRF token. *)
open Hunt.Http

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

(* the link to [path] in the mails, from its path on *)
let link_to path mails =
  let from = Option.get (Hunt.Unit.index_of mails (path ^ "?")) in
  let is_part = function 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '/' | '?' | '=' | '&' | '%' | '.' | '_' | '~' | '-' -> true | _ -> false in
  let rec till k = if k < String.length mails && is_part mails.[k] then till (k + 1) else k in
  String.sub mails from (till from - from)
