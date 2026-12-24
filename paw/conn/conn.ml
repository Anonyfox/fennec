(* The connection a request flows through — the single value every paw touches.
   Inspired by Plug's conn, with two deliberate departures that OCaml lets us make
   where the BEAM could not:

   1. TYPED assigns (see {!Assigns}) — no untyped map, no casts, and no need for
      Plug's separate [private] store (type identity already isolates keys).

   2. MUTABLE-backed, with the SAME [conn -> conn] API. A paw still returns a conn
      and pipelines still read as a |> chain, but a setter mutates in place and
      returns the same physical value, so a request flowing through N paws does not
      allocate N conn records. This is safe by construction under Eio: one conn per
      request, handled sequentially in its own fiber, never shared across fibers.
      (Caveat for contributors: because it mutates, a held reference to an "earlier"
      conn sees later changes. A linear pipeline never does this; the public type is
      abstract so callers can't depend on the fields.)

   Model: building the response (status / headers / cookies) does NOT answer — the
   pipeline keeps running; only an ANSWERER (a body, redirect, stream, halt, or
   upgrade) sets the [state] away from [Unset] and short-circuits the rest of the pipe.

   This file mirrors conn.mli's sections: consumption, readers, assigns, builders,
   answerers. Server-side only — conns never cross to the client. *)

module H = Http

(* The connection's lifecycle. [Unset] = still flowing (the pipeline continues);
   anything else = answered (downstream paws are skipped). A sum type instead of a
   handful of booleans makes [answered] one comparison and keeps illegal combinations
   (a body on an upgrade, say) unrepresentable. *)
type state =
  | Unset      (* no response yet — keep running paws *)
  | Set        (* a response body is set — answered *)
  | Halted     (* explicitly halted with no response — answered (=> 404 if nothing else) *)
  | Upgraded   (* a websocket upgrade is pending — answered *)
  | Streaming  (* a streamed response (file / chunks) is pending — answered *)

(* a response whose body the server streams rather than buffering into [resp_body] *)
type stream =
  | File of string * string                          (* path, content-type *)
  | Chunked of string * ((string -> unit) -> unit)   (* content-type, producer fed an [emit] *)

type t = {
  req : H.request;
  started_at : float;                                    (* request start stamp (epoch s), taken
                                                            once at [make] — the ONE request timer
                                                            shared by the logger, metrics, and the
                                                            response-time header (see {!Access}) *)
  mutable status : int;                                  (* response status (default 200) *)
  mutable resp_headers : (string * string) list;         (* accumulated, most-recent first *)
  mutable resp_body : string;
  mutable state : state;
  mutable upgrade : (Ws_channel.t -> unit) option;
  mutable stream : stream option;                         (* a pending streamed response *)
  mutable before_send : (H.response -> H.response) list;  (* prepended (O(1)); applied FIFO *)
  mutable before_send_last : (H.response -> H.response) list;  (* the same, after every ordinary hook *)
  mutable assigns : Assigns.t;
  (* request views parsed on first read and cached (safe: one fiber per conn) *)
  mutable query_params : (string * string) list option;
  mutable cookies : (string * string) list option;
  mutable body_params : (string * string) list option;   (* form fields *)
  mutable files : Multipart.part list option; (* multipart uploads *)
  mutable meth_override : H.meth option;                   (* set by a method-override paw *)
  mutable ip_override : string option;                     (* real client IP, set by a trusted-proxy paw *)
  mutable scheme_override : string option;                 (* forwarded scheme, set by a trusted-proxy paw *)
  mutable path_params : (string * string) list;           (* captured by a :param / *splat route *)
  mutable guard : (t -> t) option;                         (* who is asked before a route's handler runs,
                                                              and has not been asked yet: see {!enter} *)
  mutable error : string option;                           (* a short error message when the request
                                                              failed through the funnel (handler
                                                              exception / timeout); read into the
                                                              {!Access} event for the log *)
  mutable access_sink : (Access.t -> unit) option;         (* a per-request access-log sink the
                                                              {!Logger} paw installs; the server calls
                                                              it with the FINAL (post-finalize)
                                                              {!Access} event, so the log line carries
                                                              the real post-gzip size even though the
                                                              paw itself runs before finalize *)
}

(* a fresh conn for an incoming request *)
let make (req : H.request) : t =
  { req; started_at = Access.now (); status = 200; resp_headers = []; resp_body = ""; state = Unset;
    upgrade = None; stream = None; before_send = []; before_send_last = []; assigns = Assigns.empty; query_params = None;
    cookies = None; body_params = None; files = None; meth_override = None; ip_override = None;
    scheme_override = None; path_params = []; guard = None; error = None; access_sink = None }

(* ============================ server-facing consumption ====================== *)
(* What the server reads off a finished conn to write the response. Not usually
   needed in userland, but part of the contract (the server is a legitimate caller). *)

let req (c : t) : H.request = c.req

(* the buffered response the conn answered with, if any *)
let resp (c : t) : H.response option =
  match c.state with
  | Set -> Some { H.status = c.status; headers = c.resp_headers; body = c.resp_body }
  | Unset | Halted | Upgraded | Streaming -> None

(* the status + headers with an empty body — for running before_send over a streamed
   or headers-only response *)
let resp_skeleton (c : t) : H.response = { H.status = c.status; headers = c.resp_headers; body = "" }

let upgrade_handler (c : t) = c.upgrade
let stream (c : t) : stream option = c.stream

(* apply all before_send hooks to a response, in registration order (FIFO) — the
   server calls this once the final response is materialized *)
let apply_before_send (c : t) (r : H.response) : H.response =
  let r = List.fold_left (fun r f -> f r) r (List.rev c.before_send) in
  match c.before_send_last with [] -> r | last -> List.fold_left (fun r f -> f r) r (List.rev last)

(* answered = anything but Unset; the runner stops feeding paws once answered *)
let answered (c : t) : bool = c.state <> Unset

(* ============================ request readers ================================ *)

let path (c : t) : string = c.req.H.path
let raw_path (c : t) : string = c.req.H.raw_path

(* the effective method — a method-override paw may have replaced it *)
let meth (c : t) : H.meth = match c.meth_override with Some m -> m | None -> c.req.H.meth

let host (c : t) : string = c.req.H.host

(* effective scheme/IP — a trusted-proxy paw may have rewritten them from X-Forwarded-* headers *)
let scheme (c : t) : string = match c.scheme_override with Some s -> s | None -> c.req.H.scheme
let remote_ip (c : t) : string option = match c.ip_override with Some _ as ip -> ip | None -> c.req.H.remote_ip
let version (c : t) : string = c.req.H.version

(* when this request started (epoch seconds), stamped at [make]. The single timer every timing
   paw + the access log read, instead of each grabbing its own clock at entry. *)
let started_at (c : t) : float = c.started_at

(* microseconds elapsed since the request started — the request's duration so far, computed from
   the one start stamp (see {!Access.elapsed_us}). *)
let elapsed_us (c : t) : int = Access.elapsed_us ~start:c.started_at

(* record / read a short error message for the access log (set by the server's error funnel when a
   handler raises or times out). Not an answerer — purely observational. *)
let set_error (c : t) (msg : string) : t = c.error <- Some msg; c
let error (c : t) : string option = c.error

(* install / read a per-request access-log sink. The {!Logger} paw sets one; the server invokes it
   with the final post-finalize {!Access} event (so the line gets the real post-gzip size). Setting
   it twice keeps the latest (a single logger per pipeline is the norm). Not an answerer. *)
let request_access_log (c : t) (sink : Access.t -> unit) : t = c.access_sink <- Some sink; c
let access_sink (c : t) : (Access.t -> unit) option = c.access_sink

(* a request header, case-insensitive (the first value if repeated) *)
let req_header (c : t) (k : string) : string option = Headers.get c.req.H.headers k

(* all values for a (possibly repeated) request header, in order *)
let req_headers (c : t) (k : string) : string list = Headers.get_all c.req.H.headers k

(* What somebody has written is a text, or it becomes one: a database refuses other bytes, and a browser that gets them over a
   websocket hangs up. *)
let texts pairs = List.map (fun (name, value) -> (H.utf_8 name, H.utf_8 value)) pairs

(* query params, percent-decoded, parsed + cached on first read *)
let query_params (c : t) : (string * string) list =
  match c.query_params with
  | Some p -> p
  | None ->
    let p = texts (H.parse_query c.req.H.query_string) in
    c.query_params <- Some p;
    p

let query (c : t) (k : string) : string option = List.assoc_opt k (query_params c)
let query_string (c : t) : string = c.req.H.query_string

(* request cookies, parsed + cached on first read *)
let cookies (c : t) : (string * string) list =
  match c.cookies with
  | Some ck -> ck
  | None ->
    let ck =
      match Headers.get c.req.H.headers "cookie" with
      | Some h -> Cookie.parse_header h
      | None -> []
    in
    c.cookies <- Some ck;
    ck

let cookie (c : t) (name : string) : string option = List.assoc_opt name (cookies c)

(* parse the body's form fields + file parts by content type, once, into the caches *)
let ensure_body (c : t) : unit =
  if c.body_params = None then begin
    let ct = Option.value (Headers.get c.req.H.headers "content-type") ~default:"" in
    let params, files =
      if String.starts_with ~prefix:"application/x-www-form-urlencoded" (String.lowercase_ascii ct) then
        (H.parse_query c.req.H.body, [])
      else if Multipart.is_form ct then
        match Multipart.boundary_of_content_type ct with
        | Some b ->
          let parts = Multipart.parse ~boundary:b c.req.H.body in
          let fields =
            List.filter_map
              (fun (p : Multipart.part) ->
                if p.filename = None then Some (p.name, p.data) else None)
              parts
          in
          let files =
            List.filter_map
              (fun (p : Multipart.part) ->
                Option.map (fun filename -> { p with name = H.utf_8 p.name; filename = Some (H.utf_8 filename) }) p.filename)
              parts
          in
          (fields, files)
        | None -> ([], [])
      else ([], [])
    in
    c.body_params <- Some (texts params);
    c.files <- Some files
  end

let body_params (c : t) : (string * string) list = ensure_body c; Option.value c.body_params ~default:[]
let body_param (c : t) (k : string) : string option = List.assoc_opt k (body_params c)

let files (c : t) : Multipart.part list = ensure_body c; Option.value c.files ~default:[]
let file (c : t) (name : string) : Multipart.part option =
  List.find_opt (fun (p : Multipart.part) -> p.name = name) (files c)

let path_names (c : t) : string list = List.map Paw_path.utf_8 (Paw_path.names (path c))

let path_params (c : t) : (string * string) list = c.path_params
let path_param (c : t) (k : string) : string option = List.assoc_opt k c.path_params

(* a matched route's own segment is always there: asking for one it doesn't have is a typo *)
let segment (c : t) (k : string) : string =
  match List.assoc_opt k c.path_params with
  | Some v -> v
  | None ->
    invalid_arg
      (Printf.sprintf "Conn.segment: the matched route has no :%s (it has %s)" k
         (match c.path_params with [] -> "none" | ps -> String.concat ", " (List.map (fun (n, _) -> ":" ^ n) ps)))

(* of several proxies in a row each adds its own, and the first says how the client came *)
let over_https (c : t) : bool =
  let first said = String.lowercase_ascii (String.trim (List.hd (String.split_on_char ',' said))) in
  scheme c = "https" || Option.map first (req_header c "x-forwarded-proto") = Some "https"

(* the token of [Authorization: Bearer <token>] — the scheme is case-insensitive (RFC 7235) *)
let bearer (c : t) : string option =
  match req_header c "authorization" with
  | Some v when String.length v >= 7 && String.lowercase_ascii (String.sub v 0 7) = "bearer " ->
    Some (String.trim (String.sub v 7 (String.length v - 7)))
  | _ -> None

(* the value for [k], checked in order: path param, then query string, then form body *)
let param (c : t) (k : string) : string option =
  match List.assoc_opt k c.path_params with
  | Some v -> Some v
  | None -> ( match query c k with Some v -> Some v | None -> body_param c k)

(* ============================ typed assigns ================================== *)
(* request-scoped, type-safe key/value storage; no casts (see {!Assigns}) *)

let assign (c : t) (k : 'a Assigns.key) (v : 'a) : t =
  c.assigns <- Assigns.set c.assigns k v;
  c

let get (c : t) (k : 'a Assigns.key) : 'a option = Assigns.get c.assigns k
let get_exn (c : t) (k : 'a Assigns.key) : 'a = Assigns.get_exn c.assigns k

(* ============================ response builders ============================== *)
(* These mutate the response but do NOT answer (state stays Unset), so a middleware
   can set a header/cookie and let the pipeline keep running; the value survives a
   later answering paw. The sole exception is documented on [set_status]. *)

(* set/override the response status. With no prior response this DOES answer (an empty
   body) — the one set_* that's terminal; after an answering paw it just overrides. *)
let set_status code (c : t) : t =
  c.status <- code;
  if c.state = Unset then c.state <- Set;
  c

(* add a response header (assoc list; accumulates, most-recent first) *)
let set_header (c : t) (k : string) (v : string) : t =
  c.resp_headers <- (k, v) :: c.resp_headers;
  c

(* set a response cookie — a Set-Cookie header (does NOT answer) *)
let set_cookie (c : t) ?path ?domain ?max_age ?expires ?secure ?http_only ?same_site
    (name : string) (value : string) : t =
  let sc =
    Cookie.to_set_cookie ~name ~value ?path ?domain ?max_age ?expires ?secure
      ?http_only ?same_site ()
  in
  c.resp_headers <- ("set-cookie", sc) :: c.resp_headers;
  c

(* expire a cookie now (empty value, Max-Age=0, Expires in the past) *)
let delete_cookie (c : t) ?path ?domain (name : string) : t =
  let sc =
    Cookie.to_set_cookie ~name ~value:"" ?path ?domain ~max_age:0 ~expires:0.0 ()
  in
  c.resp_headers <- ("set-cookie", sc) :: c.resp_headers;
  c

(* override the effective method (used by a method-override paw) *)
let override_method (c : t) (m : H.meth) : t = c.meth_override <- Some m; c

(* override the effective client IP / scheme (used by a trusted-proxy paw from forwarded headers) *)
let override_remote_ip (c : t) (ip : string) : t = c.ip_override <- Some ip; c
let override_scheme (c : t) (s : string) : t = c.scheme_override <- Some s; c

(* set the captured path params (used by a :param/route) *)
let set_path_params (c : t) (ps : (string * string) list) : t = c.path_params <- ps; c

(* ---- between a route and its handler ---- *)

let guard (c : t) (paw : t -> t) : t = c.guard <- Some paw; c

(* a route has matched: what guards it is asked first, once *)
let enter (c : t) (handler : t -> t) : t =
  match c.guard with
  | None -> handler c
  | Some guard ->
    c.guard <- None;
    let c = guard c in
    if answered c then c else handler c

(* does the answer give away something? Not one that refuses or sends elsewhere, and not what a browser asks beforehand *)
let gives (c : t) : bool =
  match c.state with Set -> c.status < 300 && meth c <> H.OPTIONS | Streaming | Upgraded -> true | Unset | Halted -> false

(* somebody has answered without [enter]: the answer is kept back while the guard is asked *)
let check_answer (c : t) : t =
  if c.guard = None || not (gives c) then c
  else begin
    let status = c.status and headers = c.resp_headers and body = c.resp_body and state = c.state and upgrade = c.upgrade and stream = c.stream in
    c.status <- 200;
    c.resp_headers <- [];
    c.resp_body <- "";
    c.state <- Unset;
    c.upgrade <- None;
    c.stream <- None;
    enter c (fun c ->
        c.status <- status;
        c.resp_headers <- c.resp_headers @ headers;
        c.resp_body <- body;
        c.state <- state;
        c.upgrade <- upgrade;
        c.stream <- stream;
        c)
  end

(* register a hook run on the final response just before sending. O(1): we prepend and
   reverse on apply, so hooks run in registration order (FIFO). This is how a paw
   touches the RESPONSE (compression, security headers, logging) without answering. *)
let before_send ?(last = false) (c : t) (f : H.response -> H.response) : t =
  if last then c.before_send_last <- f :: c.before_send_last else c.before_send <- f :: c.before_send;
  c

(* ============================ answerers ===================================== *)
(* These set a response and short-circuit the rest of the pipeline (state <> Unset). *)

(* answer from a full {!H.response}. Pre-set headers (from set_header) are preserved;
   the answer's content-type wins so exactly one ships. *)
let respond (c : t) (r : H.response) : t =
  c.status <- r.H.status;
  let prior =
    if Headers.mem r.H.headers "content-type" then
      Headers.delete c.resp_headers "content-type"
    else c.resp_headers
  in
  c.resp_headers <- r.H.headers @ prior;
  c.resp_body <- r.H.body;
  c.state <- Set;
  c

let fail ?error (c : t) (r : H.response) : t =
  c.error <- error;
  c.resp_headers <- (if Headers.mem r.H.headers "cache-control" then [] else [ ("cache-control", "no-store") ]);
  c.stream <- None;
  c.upgrade <- None;
  respond c r

(* without a status of its own an answer has the one that was set before it: 200, unless [set_status] was there *)
let send ?status ?headers ~content_type (c : t) (body : string) : t =
  respond c (H.respond ~status:(Option.value status ~default:c.status) ?headers ~content_type body)

let text ?status ?headers = send ?status ?headers ~content_type:"text/plain; charset=utf-8"
let html ?status ?headers = send ?status ?headers ~content_type:"text/html; charset=utf-8"
let json ?status ?headers = send ?status ?headers ~content_type:"application/json"

(* answer with a redirect: a Location header + a 3xx status (302 by default) *)
(* the default status follows the request: after a POST (or any unsafe method) it is 303 See Other —
   "GET this next", the post-redirect-get status; after a GET/HEAD, 302 Found *)
let redirect ?status (c : t) (location : string) : t =
  let status =
    match status with
    | Some s -> s
    | None when c.status / 100 = 3 -> c.status
    | None -> ( match c.req.H.meth with H.GET | H.HEAD -> 302 | _ -> 303)
  in
  c.resp_headers <- ("location", Paw_path.address location) :: c.resp_headers;
  c.status <- status;
  if c.state = Unset then (c.resp_body <- ""; c.state <- Set);
  c

(* RFC 6266 Content-Disposition for an attachment: a sanitized ASCII [filename="…"] (control chars,
   quotes and backslashes neutralized so a crafted name can't inject a header) PLUS an RFC 5987
   [filename*=UTF-8''…] so non-ASCII names survive in modern browsers. Only the basename is used. *)
let attachment_disposition (filename : string) : string =
  let base = Filename.basename filename in
  let ascii = String.map (fun ch -> if ch = '"' || ch = '\\' || Char.code ch < 0x20 || Char.code ch > 0x7e then '_' else ch) base in
  Printf.sprintf "attachment; filename=\"%s\"; filename*=UTF-8''%s" ascii (H.percent_encode base)

(* stream a file from disk; the content type defaults to the path's MIME type. [download:name] serves
   it as an attachment (the browser saves it as [name] instead of rendering it). *)
let send_file (c : t) ?content_type ?download ~(path : string) () : t =
  let ct = match content_type with Some t -> t | None -> Mime.of_path path in
  let c = match download with Some name -> set_header c "content-disposition" (attachment_disposition name) | None -> c in
  c.stream <- Some (File (path, ct));
  c.state <- Streaming;
  c

(* answer with in-memory bytes as a downloadable attachment (a generated CSV / PDF / report). The
   content type defaults to [filename]'s MIME type. *)
let download (c : t) ?content_type ~(filename : string) (body : string) : t =
  let ct = match content_type with Some t -> t | None -> Mime.of_path filename in
  send (set_header c "content-disposition" (attachment_disposition filename)) ~content_type:ct body

(* stream a chunked (Transfer-Encoding: chunked) body: [produce emit] is run by the
   server, calling [emit] for each chunk. Use content-type "text/event-stream" for SSE. *)
let send_chunked (c : t) ?(content_type = "application/octet-stream")
    (produce : (string -> unit) -> unit) : t =
  c.stream <- Some (Chunked (content_type, produce));
  c.state <- Streaming;
  c

(* answer by upgrading to a websocket; [setup] receives the live channel *)
let upgrade (c : t) (setup : Ws_channel.t -> unit) : t =
  c.upgrade <- Some setup;
  c.state <- Upgraded;
  c

(* explicitly halt without a response — rare; mostly answering implies a halt *)
let halt (c : t) : t =
  if c.state = Unset then c.state <- Halted;
  c

(* a compact toplevel rendering — method, path, and the response status once one is set — so a [Conn.t]
   shows as e.g. [<conn GET /users → 200>] in the REPL instead of [<abstr>]. `fennec console` installs it. *)
let pp fmt (c : t) =
  let status = match resp c with Some r -> Printf.sprintf " \xe2\x86\x92 %d" r.H.status | None -> "" in
  Format.fprintf fmt "<conn %s %s%s>" (H.string_of_meth (meth c)) (path c) status

(* The conn a RENDER is serving — bound around an SSR app's render (Endpoint.app), so a page's
   server-only data fetcher can read the session / a cookie / the signed-in user the way a Next server
   component reads cookies(). Fiber-local (concurrent renders never share it; forked fetch fibers inherit
   it); a plain ref when no Eio scheduler runs (unit tests). Only renders pay for the binding — a plain
   route never touches it. *)
let _current_key : t Eio.Fiber.key = Eio.Fiber.create_key ()
let _current_fallback : t option ref = ref None

let current () =
  match (try Eio.Fiber.get _current_key with Stdlib.Effect.Unhandled _ -> None) with
  | Some c -> Some c
  | None -> !_current_fallback

let with_current c f =
  match (try `Eio (ignore (Eio.Fiber.get _current_key : t option)) with Stdlib.Effect.Unhandled _ -> `Plain) with
  | `Eio () -> Eio.Fiber.with_binding _current_key c f
  | `Plain ->
    let saved = !_current_fallback in
    _current_fallback := Some c;
    Fun.protect f ~finally:(fun () -> _current_fallback := saved)

(* ──── helpers ──── *)

let contains_ hay sub =
  let n = String.length hay and m = String.length sub in
  let rec go i = i + m <= n && (String.sub hay i m = sub || go (i + 1)) in
  m = 0 || go 0

let req_ ?(meth = H.GET) path = H.make_request ~meth ~path ()

(* ──── conn basics ──── *)

let%test "fresh not answered" =
  not (answered (make (req_ "/x")))

let%test "text answers" =
  answered (text (make (req_ "/x")) "hi")

let%test_unit "text body" =
  let c = text (make (req_ "/x")) "hi" in
  Hunt_unit.check_eq "text body"
    ~expected:"hi" ~got:(match resp c with Some r -> r.H.body | None -> "")

let%test "json status" =
  let c = json ~status:201 (make (req_ "/y")) "{}" in
  (match resp c with Some r -> r.H.status | None -> 0) = 201

let%test "explicit halt answers" =
  answered (halt (make (req_ "/z")))

let%test "conn assign/get" =
  let k : int Assigns.key = Assigns.key "k" in
  let c = assign (make (req_ "/")) k 5 in
  get c k = Some 5

let%test "req_header ci" =
  let c = make { (req_ "/") with H.headers = [ ("X-Foo", "bar") ] } in
  req_header c "x-foo" = Some "bar"

(* ──── query params ──── *)

let%test "conn query decoded" =
  let c = make (H.make_request ~meth:H.GET ~path:"/s" ~query_string:"q=a+b&n=2" ()) in
  query c "q" = Some "a b"

let%test "conn query other" =
  let c = make (H.make_request ~meth:H.GET ~path:"/s" ~query_string:"q=a+b&n=2" ()) in
  query c "n" = Some "2"

let%test "conn query missing" =
  let c = make (H.make_request ~meth:H.GET ~path:"/s" ~query_string:"q=a+b&n=2" ()) in
  query c "z" = None

(* ──── request metadata ──── *)

let%test_unit "conn host" =
  let c = make (H.make_request ~meth:H.GET ~path:"/" ~host:"example.com" ~scheme:"https"
                  ~remote_ip:(Some "1.2.3.4") ()) in
  Hunt_unit.check_eq "conn host" ~expected:"example.com" ~got:(host c)

let%test_unit "conn scheme" =
  let c = make (H.make_request ~meth:H.GET ~path:"/" ~host:"example.com" ~scheme:"https"
                  ~remote_ip:(Some "1.2.3.4") ()) in
  Hunt_unit.check_eq "conn scheme" ~expected:"https" ~got:(scheme c)

let%test "who came over https: the connection says so or a proxy, and a header takes nothing away" =
  let came scheme said = over_https (make (H.make_request ~meth:H.GET ~path:"/" ~scheme ~headers:(match said with "" -> [] | said -> [ ("X-Forwarded-Proto", said) ]) ())) in
  List.for_all (came "https") [ ""; "http"; "nonsense" ]
  && List.for_all (came "http") [ "https"; "HTTPS"; " https , http" ]
  && not (List.exists (came "http") [ ""; "http"; "http, https"; ","; "wss" ])

let%test "conn remote_ip" =
  let c = make (H.make_request ~meth:H.GET ~path:"/" ~host:"example.com" ~scheme:"https"
                  ~remote_ip:(Some "1.2.3.4") ()) in
  remote_ip c = Some "1.2.3.4"

(* ──── cookies ──── *)

let%test "conn cookie read" =
  let c = make { (req_ "/") with H.headers = [ ("Cookie", "sid=abc; theme=dark") ] } in
  cookie c "sid" = Some "abc"

let%test "conn cookie other" =
  let c = make { (req_ "/") with H.headers = [ ("Cookie", "sid=abc; theme=dark") ] } in
  cookie c "theme" = Some "dark"

let%test "conn cookie missing" =
  let c = make { (req_ "/") with H.headers = [ ("Cookie", "sid=abc; theme=dark") ] } in
  cookie c "nope" = None

(* ──── response cookies ──── *)

let%test "set_cookie does not answer" =
  not (answered (set_cookie (make (req_ "/")) "sid" "xyz"))

let%test "one Set-Cookie emitted" =
  let c = json (set_cookie (make (req_ "/")) "sid" "xyz") "{}" in
  let setcs = match resp c with
    | Some r -> Headers.get_all r.H.headers "set-cookie"
    | None -> []
  in
  List.length setcs = 1

let%test "Set-Cookie carries the value" =
  let c = json (set_cookie (make (req_ "/")) "sid" "xyz") "{}" in
  let setcs = match resp c with
    | Some r -> Headers.get_all r.H.headers "set-cookie"
    | None -> []
  in
  match setcs with [ s ] -> contains_ s "sid=xyz" | _ -> false

(* ──── form body params ──── *)

let%test "body_param decoded" =
  let c = make (H.make_request ~meth:H.POST ~path:"/"
                  ~headers:[ ("content-type", "application/x-www-form-urlencoded") ]
                  ~body:"a=1&b=hello+world" ()) in
  body_param c "b" = Some "hello world"

let%test "param falls back to the body" =
  let c = make (H.make_request ~meth:H.POST ~path:"/"
                  ~headers:[ ("content-type", "application/x-www-form-urlencoded") ]
                  ~body:"a=1&b=hello+world" ()) in
  param c "a" = Some "1"

let%test "param prefers the query string" =
  let c = make (H.make_request ~meth:H.POST ~path:"/" ~query_string:"a=q"
                  ~headers:[ ("content-type", "application/x-www-form-urlencoded") ] ~body:"a=b" ()) in
  param c "a" = Some "q"

let%test "what comes in is a text, or it becomes one" =
  let conn content_type body = make (H.make_request ~meth:H.POST ~path:"/" ~query_string:"q=%FF" ~headers:[ ("content-type", content_type) ] ~body ()) in
  let upload =
    conn "multipart/form-data; boundary=B"
      "--B\r\nContent-Disposition: form-data; name=\"t\"\r\n\r\na\xff\r\n--B\r\nContent-Disposition: form-data; name=\"f\"; filename=\"\xe4.txt\"\r\n\r\n\xff\x00\r\n--B--\r\n"
  in
  query upload "q" = Some "\u{FFFD}"
  && body_param (conn "application/x-www-form-urlencoded" "t=a%FF&u=gr%C3%BCn") "t" = Some "a\u{FFFD}"
  && body_param upload "t" = Some "a\u{FFFD}"
  && match file upload "f" with Some f -> f.filename = Some "\u{FFFD}.txt" && f.data = "\xff\x00" | None -> false

(* ──── multipart file upload ──── *)

let%test_unit "uploaded file" =
  let mp =
    "--B\r\nContent-Disposition: form-data; name=\"f\"; filename=\"x.txt\"\r\n\
     Content-Type: text/plain\r\n\r\nDATA\r\n--B--\r\n"
  in
  let c = make (H.make_request ~meth:H.POST ~path:"/"
                  ~headers:[ ("content-type", "multipart/form-data; boundary=B") ] ~body:mp ()) in
  match file c "f" with
  | Some p ->
    Hunt_unit.check "uploaded filename" (p.Multipart.filename = Some "x.txt");
    Hunt_unit.check_eq "uploaded data" ~expected:"DATA" ~got:p.Multipart.data
  | None -> Hunt_unit.check "uploaded file present" false

(* ──── build-vs-answer + state ──── *)

let%test "set_header does not answer" =
  not (answered (set_header (make (req_ "/")) "X-A" "1"))

let%test "answered after json" =
  answered (json (set_header (make (req_ "/")) "X-A" "1") "{}")

let%test "pre-set header preserved through the answer" =
  let c = json (set_header (make (req_ "/")) "X-A" "1") "{}" in
  let hdrs = match resp c with Some r -> r.H.headers | None -> [] in
  List.mem ("X-A", "1") hdrs

let%test "answer's content-type merged in too" =
  let c = json (set_header (make (req_ "/")) "X-A" "1") "{}" in
  let hdrs = match resp c with Some r -> r.H.headers | None -> [] in
  List.exists (fun (k, _) -> String.lowercase_ascii k = "content-type") hdrs

let%test "before_send FIFO order" =
  let order = ref [] in
  let c = make (req_ "/") in
  let c = before_send c (fun r -> order := "a" :: !order; r) in
  let c = before_send c (fun r -> order := "b" :: !order; r) in
  let c = text c "x" in
  let _ = apply_before_send c (Option.value (resp c) ~default:(H.text "")) in
  List.rev !order = [ "a"; "b" ]

let%test "a ~last hook sees the response after every ordinary one, even those registered later" =
  let order = ref [] in
  let c = make (req_ "/") in
  let c = before_send ~last:true c (fun r -> order := "last" :: !order; r) in
  let c = before_send c (fun r -> order := "a" :: !order; r) in
  let c = before_send c (fun r -> order := "b" :: !order; r) in
  let c = text c "x" in
  let _ = apply_before_send c (Option.value (resp c) ~default:(H.text "")) in
  List.rev !order = [ "a"; "b"; "last" ]

let%test "a redirect after a POST is 303 See Other, after a GET 302; an explicit status wins" =
  let r meth = Option.get (resp (redirect (make (H.make_request ~meth ~path:"/" ())) "/next")) in
  (r H.POST).H.status = 303 && (r H.DELETE).H.status = 303 && (r H.GET).H.status = 302
  && (Option.get (resp (redirect ~status:301 (make (H.make_request ~meth:H.POST ~path:"/" ())) "/x"))).H.status = 301

let%test "status answers" =
  answered (set_status 204 (make (req_ "/")))

let%test "status code" =
  let c = set_status 204 (make (req_ "/")) in
  (match resp c with Some r -> r.H.status | None -> 0) = 204

let%test_unit "an answer has the status that was set before it, unless it names one itself" =
  let sent what expected build = Hunt_unit.check_eq what ~expected:(string_of_int expected) ~got:(string_of_int (Option.get (resp (build (make (req_ "/"))))).status) in
  sent "a text" 200 (fun c -> text c "hi");
  sent "a created one" 201 (fun c -> json (set_status 201 c) "{}");
  sent "its own" 202 (fun c -> json ~status:202 (set_status 201 c) "{}");
  sent "a page" 404 (fun c -> html (set_status 404 c) "<h1>lost</h1>");
  sent "a download" 206 (fun c -> download (set_status 206 c) ~filename:"a.csv" "a,b");
  sent "a redirect for good" 301 (fun c -> redirect (set_status 301 c) "/new");
  sent "a redirect is one" 302 (fun c -> redirect (set_status 200 c) "/new")

let%test "halt answers" =
  answered (halt (make (req_ "/")))

let%test "halt has no response" =
  resp (halt (make (req_ "/"))) = None

let%test "header added post-answer is present" =
  let c = set_header (text (make (req_ "/")) "body") "X-Late" "y" in
  match resp c with Some r -> List.mem ("X-Late", "y") r.H.headers | None -> false

let%test "exactly one content-type after answer" =
  let c = json (set_header (make (req_ "/")) "content-type" "text/plain") "{}" in
  let cts = match resp c with
    | Some r -> List.filter (fun (k, _) -> String.lowercase_ascii k = "content-type") r.H.headers
    | None -> []
  in
  List.length cts = 1

let%test "the answerer's content-type wins" =
  let c = json (set_header (make (req_ "/")) "content-type" "text/plain") "{}" in
  let cts = match resp c with
    | Some r -> List.filter (fun (k, _) -> String.lowercase_ascii k = "content-type") r.H.headers
    | None -> []
  in
  List.assoc_opt "content-type" cts = Some "application/json"

(* ──── full surface ──── *)

let%test_unit "req returns the request" =
  let base = H.make_request ~meth:H.GET ~path:"/p" ~query_string:"a=1" ~host:"h" ~scheme:"https"
               ~remote_ip:(Some "1.2.3.4") ~version:"HTTP/1.1"
               ~headers:[ ("X-M", "a"); ("X-M", "b"); ("Cookie", "c=1") ] () in
  Hunt_unit.check_eq "req returns the request" ~expected:"/p" ~got:(req (make base)).H.path

let%test_unit "path" =
  let base = H.make_request ~meth:H.GET ~path:"/p" () in
  Hunt_unit.check_eq "path" ~expected:"/p" ~got:(path (make base))

let%test_unit "version" =
  let base = H.make_request ~meth:H.GET ~path:"/p" ~version:"HTTP/1.1" () in
  Hunt_unit.check_eq "version" ~expected:"HTTP/1.1" ~got:(version (make base))

let%test "req_headers (all values)" =
  let base = H.make_request ~meth:H.GET ~path:"/p"
               ~headers:[ ("X-M", "a"); ("X-M", "b") ] () in
  req_headers (make base) "x-m" = [ "a"; "b" ]

let%test "query_params (list)" =
  let base = H.make_request ~meth:H.GET ~path:"/p" ~query_string:"a=1" () in
  query_params (make base) = [ ("a", "1") ]

let%test "cookies (list)" =
  let base = H.make_request ~meth:H.GET ~path:"/p"
               ~headers:[ ("Cookie", "c=1") ] () in
  cookies (make base) = [ ("c", "1") ]

let%test "body_params (list)" =
  let c = make (H.make_request ~meth:H.POST ~path:"/"
                  ~headers:[ ("content-type", "application/x-www-form-urlencoded") ] ~body:"k=v" ()) in
  body_params c = [ ("k", "v") ]

let%test "files (list, none)" =
  let c = make (H.make_request ~meth:H.POST ~path:"/"
                  ~headers:[ ("content-type", "application/x-www-form-urlencoded") ] ~body:"k=v" ()) in
  files c = []

let%test "set_path_params + path_params" =
  let c = set_path_params (make (req_ "/")) [ ("id", "7") ] in
  path_params c = [ ("id", "7") ]

let%test "segment: the matched route's own value; a name it lacks is a typo, named as such" =
  let c = set_path_params (make (req_ "/")) [ ("slug", "dune-loop") ] in
  segment c "slug" = "dune-loop"
  && (match segment c "id" with _ -> false | exception Invalid_argument m -> m = "Conn.segment: the matched route has no :id (it has :slug)")

let%test "get_exn returns the value" =
  let k : int Assigns.key = Assigns.key "n" in
  get_exn (assign (make (req_ "/")) k 9) k = 9

let%test "get_exn raises on a missing key" =
  let k : int Assigns.key = Assigns.key "n" in
  try ignore (get_exn (make (req_ "/")) k); false with Invalid_argument _ -> true

let%test "override_method changes the effective method" =
  let c = override_method (make (req_ "/")) H.DELETE in
  meth c = H.DELETE

let%test "respond sets status + body" =
  let c = respond (make (req_ "/")) (H.text ~status:418 "teapot") in
  (match resp c with Some r -> (r.H.status, r.H.body) | None -> (0, "")) = (418, "teapot")

let%test "resp_skeleton keeps headers, empties the body" =
  let c = set_header (make (req_ "/")) "X-S" "1" in
  let sk = resp_skeleton c in
  sk.H.body = "" && List.mem ("X-S", "1") sk.H.headers

let%test "redirect: 301 + Location + answered" =
  let c = redirect ~status:301 (make (req_ "/")) "/new" in
  answered c
  && (match resp c with Some r -> r.H.status = 301 && List.mem ("location", "/new") r.H.headers | None -> false)

let%test "delete_cookie expires the cookie (Max-Age=0)" =
  let c = text (delete_cookie (make (req_ "/")) "sid") "x" in
  match resp c with
  | Some r ->
    (match Headers.get_all r.H.headers "set-cookie" with
     | [ s ] -> contains_ s "Max-Age=0"
     | _ -> false)
  | None -> false

let%test "upgrade: handler set, answered, no buffered resp" =
  let c = upgrade (make (req_ "/")) (fun _ -> ()) in
  upgrade_handler c <> None && answered c && resp c = None

let%test "send_file sets a File stream + answers" =
  let c = send_file (make (req_ "/")) ~path:"/tmp/x.txt" () in
  answered c && (match stream c with Some (File (p, _)) -> p = "/tmp/x.txt" | _ -> false)

let%test "send_file ~download adds an attachment Content-Disposition" =
  let c = send_file (make (req_ "/")) ~download:"report.csv" ~path:"/tmp/x.csv" () in
  match Headers.get (resp_skeleton c).H.headers "content-disposition" with Some v -> Hunt_unit.contains v {|filename="report.csv"|} | None -> false

let%test "download answers with the body + attachment header + MIME content-type" =
  let r = Option.get (resp (download (make (req_ "/")) ~filename:"export.csv" "a,b\n1,2\n")) in
  r.H.body = "a,b\n1,2\n" && (match Headers.get r.H.headers "content-type" with Some ct -> Hunt_unit.contains ct "text/csv" | None -> false) && (match Headers.get r.H.headers "content-disposition" with Some v -> Hunt_unit.contains v {|filename="export.csv"|} | None -> false)

let%test "download sanitizes a quote in the filename (no header injection) + unicode filename*" =
  let r = Option.get (resp (download (make (req_ "/")) ~filename:"a\"b.txt" "x")) in
  match Headers.get r.H.headers "content-disposition" with
  | Some v -> (not (Hunt_unit.contains v "\"a\"b.txt\"")) && Hunt_unit.contains v "filename*=UTF-8''"
  | None -> false

let%test "download strips a path to its basename" =
  let r = Option.get (resp (download (make (req_ "/")) ~filename:"/etc/passwd" "x")) in
  match Headers.get r.H.headers "content-disposition" with Some v -> Hunt_unit.contains v {|filename="passwd"|} && not (Hunt_unit.contains v "/etc/") | None -> false

let%test_unit "send_chunked content-type" =
  let c = send_chunked (make (req_ "/")) ~content_type:"text/event-stream" (fun emit -> emit "a"; emit "b") in
  match stream c with
  | Some (Chunked (ct, _produce)) ->
    Hunt_unit.check_eq "send_chunked content-type" ~expected:"text/event-stream" ~got:ct
  | _ -> Hunt_unit.check "send_chunked sets a Chunked stream" false

let%test "send_chunked producer emits in order" =
  let c = send_chunked (make (req_ "/")) ~content_type:"text/event-stream" (fun emit -> emit "a"; emit "b") in
  let got = ref [] in
  (match stream c with
   | Some (Chunked (_ct, produce)) -> produce (fun s -> got := s :: !got)
   | _ -> ());
  List.rev !got = [ "a"; "b" ]

let%test "pp renders method and path compactly (the REPL printer)" =
  Format.asprintf "%a" pp (make (req_ ~meth:H.POST "/users")) = "<conn POST /users>"
