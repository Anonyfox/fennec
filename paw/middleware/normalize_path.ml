(* Whoever writes a path with too many slashes, a "." or a ".." finds it all the same: a request has the one form of its path. This
   sends them on to that form, with a 308 (permanent, method- and body-preserving, so a POST to ["/x/"] comes again as a POST to
   ["/x"]), for caches and search engines, to which two addresses are two pages. How a letter is escaped is no reason: a proxy on the
   way may write that as it likes, and the browser would go in a circle. *)

module Conn = Conn
module H = Http

let slashes = String.fold_left (fun n c -> if c = '/' then n + 1 else n) 0

let make ?(status = 308) () : Pipeline.t =
 fun c ->
  let path = Conn.path c and raw = Conn.raw_path c in
  (* nearly always the same string *)
  if raw == path || slashes raw <= slashes path then c
  else match Conn.query_string c with "" -> Conn.redirect ~status c path | query -> Conn.redirect ~status c (path ^ "?" ^ query)

(* ──── normalize_path tests ──── *)

let conn_ ?(query_string = "") path = Conn.make (H.make_request ~meth:H.GET ~path ~query_string ())
let declined c = Conn.resp c = None
let loc_ c = let r = Option.value (Conn.resp c) ~default:(H.text "") in (r.H.status, Headers.get r.H.headers "location")

let%test "trailing slash redirects 308 to canonical" = loc_ (make () (conn_ "/foo/")) = (308, Some "/foo")
let%test "multiple trailing slashes collapse" = loc_ (make () (conn_ "/a/b///")) = (308, Some "/a/b")
let%test "preserves the query string" = loc_ (make () (conn_ ~query_string:"x=1" "/foo/")) = (308, Some "/foo?x=1")
let%test "root is left alone" = declined (make () (conn_ "/"))
let%test "no trailing slash declines" = declined (make () (conn_ "/foo"))
let%test "empty names and steps, which lead nowhere else" =
  loc_ (make () (conn_ "/a//b")) = (308, Some "/a/b") && loc_ (make () (conn_ "/x/.././a")) = (308, Some "/a") && loc_ (make () (conn_ "//evil.example/")) = (308, Some "/evil.example")
let%test "how a letter is escaped is no reason" = declined (make () (conn_ "/it%27s/%61")) && declined (make () (conn_ "/gr%c3%bcn"))
let%test "custom status" = fst (loc_ (make ~status:301 () (conn_ "/foo/"))) = 301
