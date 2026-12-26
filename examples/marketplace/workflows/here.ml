(* Of the request that is answered: who asks, and where they are. Its pages are drawn on the server alone, so they ask directly. *)

module Accounts = Fennec.Accounts

let face () : Site_nav.face =
  match Access.face_of (Accounts.me ()) with Guest -> Guest | Seeker -> Seeker | Employer -> Employer | Moderator -> Moderator

let who () = match Accounts.me () with Some u -> Access.label_of u | None -> ""

(* the organization of an employer *)
let my_org () = Option.bind (Accounts.me ()) Access.org_of

(* the address of this page with its query: where a sign-in leads back to *)
let address () =
  match Paw.Conn.current () with
  | Some c -> ( match Paw.Conn.query_string c with "" -> Paw.Conn.path c | q -> Paw.Conn.path c ^ "?" ^ q)
  | None -> "/"

let sign_in_href () = "/login?next=" ^ Fur.Url.encode (address ())
