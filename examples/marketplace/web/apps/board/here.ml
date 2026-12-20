(* The request a board page is rendering, read the server way. This is a STATIC app (main.mlx:
   [let static = true]): its pages run only on the server, so a page reads the signed-in user, their face
   and the database directly, like a PHP or Rails view. *)

let conn () = Paw.Conn.current ()

(* the CSRF hidden field every POST form on the page carries (the framework's own) *)
let csrf () = match conn () with Some c -> Fennec.Fur.Handler.csrf_field c | None -> Fur.text ""

let user_id () = Option.bind (conn ()) Fennec.Accounts.user_id
let face () = Access.face_of (user_id ())

let nav_face () : Site_nav.face =
  match face () with Guest -> Guest | Seeker -> Seeker | Employer -> Employer | Moderator -> Moderator

let who () = match user_id () with Some u -> Access.label_of u | None -> ""
let now () = Unix.gettimeofday ()

(* the org of the signed-in employer *)
let my_org () = Option.bind (user_id ()) Access.org_of

(* this page's own path + query — the [next] a sign-in link carries back *)
let here () =
  match conn () with
  | Some c -> ( match Paw.Conn.query_string c with "" -> Paw.Conn.path c | q -> Paw.Conn.path c ^ "?" ^ q)
  | None -> "/"

let sign_in_href () = "/login?next=" ^ Paw.Http.percent_encode (here ())

(* the one-line notice a POST redirected back with (?done= / ?error=) *)
let notices () = Notice.make ~done_:(Fur.query "done") ~error:(Fur.query "error") () ()

(* a JSON string literal for the JobPosting JSON-LD — never closes the <script> early *)
let json_string s =
  let b = Buffer.create (String.length s + 2) in
  Buffer.add_char b '"';
  String.iter
    (function
      | '"' -> Buffer.add_string b "\\\"" | '\\' -> Buffer.add_string b "\\\\" | '\n' -> Buffer.add_string b "\\n"
      | '<' -> Buffer.add_string b "\\u003c"
      | c when Char.code c < 0x20 -> Buffer.add_string b (Printf.sprintf "\\u%04x" (Char.code c))
      | c -> Buffer.add_char b c)
    s;
  Buffer.add_char b '"';
  Buffer.contents b

let site () = Paw.Url.base ()

(* "2026-12-20" (UTC) *)
let day t =
  let tm = Unix.gmtime t in
  Printf.sprintf "%04d-%02d-%02d" (tm.tm_year + 1900) (tm.tm_mon + 1) tm.tm_mday

(* a description's paragraphs *)
let paragraphs s = String.split_on_char '\n' s |> List.map String.trim |> List.filter (( <> ) "")
