(** Paw — a small, complete HTTP toolkit for OCaml/Eio. This module is the whole
    public surface; the implementation is organized in folders (http/, conn/,
    pipeline/, ws/, dev/). A paw touches a connection ([Conn.t -> Conn.t]); compose
    with {!seq}, the first to answer wins. *)

(* the paw algebra — a paw is [Conn.t -> Conn.t]; compose with [seq], the first to answer wins.
   The route/middleware verbs (get/use/…) below build {!Endpoint}s; the raw route-as-paw forms live
   under {!Route}. *)
type t = Pipeline.t

let seq = Pipeline.seq
let pass = Pipeline.pass

(* [prefix] itself or a path below it, on a segment boundary ("/admin" covers "/admin", "/admin/",
   "/admin/x" — never "/administrator"); "/" or "" covers everything *)
let covers prefix path =
  let n = String.length prefix in
  n <= 1
  || String.starts_with ~prefix path
     && (String.length path = n || path.[n] = '/' || prefix.[n - 1] = '/')

let under prefixes paw c = if List.exists (fun p -> covers p (Conn.path c)) prefixes then paw c else c
let except prefixes paw c = if List.exists (fun p -> covers p (Conn.path c)) prefixes then c else paw c

let%test "under: a prefix covers itself and below, on segment boundaries only" =
  covers "/admin" "/admin" && covers "/admin" "/admin/x" && covers "/admin/" "/admin/x"
  && (not (covers "/admin" "/administrator")) && (not (covers "/admin" "/")) && covers "/" "/anything"
let%test "except: everything but the named prefixes" =
  let hits = ref 0 in
  let tag : t = fun c -> incr hits; c in
  let ran path =
    let before = !hits in
    ignore (except [ "/login"; "/invite" ] tag (Conn.make (Http.make_request ~meth:Http.GET ~path ())));
    !hits > before
  in
  ran "/" && ran "/dens/7" && ran "/invitee" && (not (ran "/login")) && not (ran "/invite/abc")

let run = Pipeline.run
let run_conn = Pipeline.run_conn
let fallthrough = Pipeline.fallthrough

(** {1 Route-as-paw primitives} *)

(* Build a single self-contained route — a paw answering one method+path, declining otherwise — for
   mounting (via {!use}) or composing. The {!Endpoint} verbs ({!get}/{!post}/…) are what an app
   reaches for; these are for reusable, mountable routes (what the accounts paws emit). *)
module Route = struct
  let on = Pipeline.on
  let get = Pipeline.get
  let post = Pipeline.post
  let put = Pipeline.put
  let delete = Pipeline.delete
  let patch = Pipeline.patch
end

(** {1 Serve — the one-call entry point} *)

(* Builds the router of the hosts and runs the server, with an event loop of its own. What cannot work ends it before it listens: two
   handlers for one route, a port that somebody else has, a setting that nobody can understand. For an event loop or a router that is
   there already, there are Host_router.build and Server.run. *)
let serve ?tls ?acme ?on_error ?(on_listen = fun listening -> Printf.eprintf "paw: %s\n%!" (Server.in_words listening)) endpoints =
  let refuse why = Printf.eprintf "paw: %s\n%!" why; exit 1 in
  (match List.concat_map Endpoint.conflicts endpoints with [] -> () | several -> refuse (String.concat "\npaw: " several));
  match Host_router.build (List.map (fun e -> (Endpoint.name e, Endpoint.hosts e, e)) endpoints) with
  | Error several -> refuse (Host_router.describe_errors several)
  | Ok router -> (
    Server.main @@ fun env ->
    match Https.choose ~dev:(Dev_proto.is_dev ()) ~net:(Eio.Stdenv.net env) ~clock:(Eio.Stdenv.clock env) ?tls ?acme endpoints with
    | Error why -> refuse why
    | Ok https -> (
      match Server.run ?https ?on_error ~on_listen ~env router with
      | Ok () -> ()
      | Error (`Port_in_use port) -> refuse (Printf.sprintf "port %d is already in use" port)
      | Error (`Bad_plan why) -> refuse why))

(* render framework errors (404/405/500/503) as JSON instead of plain text — for an API,
   [Paw.serve ~on_error:Paw.json_errors apps]. The default (plain text) needs no wiring. *)
let json_errors = Server.json_on_error

(** {1 The connection} *)
module Conn = Conn

module Assigns = Assigns

(** {1 Handler shortcuts} *)

(* The verbs reached for in nearly every paw, lifted to [Paw.] from {!Conn}. Reads pull a value OUT
   (conn-first); writes thread the connection THROUGH (conn-LAST), so a handler reads, then pipes the
   response — Elixir/Plug style:

     let create c =
       let title = Option.value (Paw.param c "title") ~default:"" in
       c |> Paw.set_status 201 |> Paw.set_cookie "sid" sid |> Paw.json (encode title)

   Reach for {!Conn} directly for the long tail (files, streaming, raw header lists, …). *)

(* reads — point-free aliases of {!Conn}, so go-to-definition + stack traces land there *)
let param = Conn.param
let segment = Conn.segment
let bearer = Conn.bearer
let query = Conn.query
let cookie = Conn.cookie
let header = Conn.req_header
let body_param = Conn.body_param
let file = Conn.file
let files = Conn.files

(* writes — conn-LAST, so they compose with [|>] *)
let set_status = Conn.set_status
let set_header k v c = Conn.set_header c k v

let set_cookie ?path ?domain ?max_age ?expires ?secure ?http_only ?same_site name value c =
  Conn.set_cookie c ?path ?domain ?max_age ?expires ?secure ?http_only ?same_site name value

let delete_cookie ?path ?domain name c = Conn.delete_cookie c ?path ?domain name
let respond resp c = Conn.respond c resp
let html ?status ?headers body c = Conn.html ?status ?headers c body
let json ?status ?headers body c = Conn.json ?status ?headers c body
let text ?status ?headers body c = Conn.text ?status ?headers c body
let send ?status ?headers ~content_type body c = Conn.send ?status ?headers ~content_type c body

let%test "send: the one content type it names, the headers beside it" =
  let c = send ~content_type:"application/rss+xml" ~headers:[ ("cache-control", "max-age=60") ] "<rss/>"
      (Conn.make (Http.make_request ~meth:Http.GET ~path:"/feed.xml" ())) in
  match Conn.resp c with
  | Some r ->
    List.filter (fun (k, _) -> String.lowercase_ascii k = "content-type") r.Http.headers = [ ("content-type", "application/rss+xml") ]
    && List.mem ("cache-control", "max-age=60") r.Http.headers && r.Http.body = "<rss/>" && r.Http.status = 200
  | None -> false
let redirect ?status url c = Conn.redirect ?status c url
let send_file ?content_type ?download ~path c = Conn.send_file c ?content_type ?download ~path ()
let download ?content_type ~filename body c = Conn.download c ?content_type ~filename body

(* Server-Sent Events with a labelled [push] for the common case (data events, optionally named) — no
   need to spell out {!Sse.data}. Reach for {!Sse.stream} directly for full control. *)
let sse (producer : push:(?event:string -> ?id:string -> ?retry:int -> string -> unit) -> unit) c =
  Sse.stream c (fun ~push -> producer ~push:(fun ?event ?id ?retry data -> push (Sse.data ?event ?id ?retry data)))

(** {1 The endpoint — flat-pipe app assembly}

    Start with [endpoint] and pipe middleware and routes onto it, one per line; hand the result(s) to
    {!serve}. These are {!Endpoint} verbs lifted to [Paw.] (the endpoint is the last argument, so they
    chain with [|>]); the raw route-as-paw forms are under {!Route}. *)

(* [endpoint ()] — an empty endpoint to pipe onto (config via [~name] / [~hosts]). *)
let endpoint ?(name = "app") ?(hosts = [ "*" ]) () = Endpoint.make ~name ~hosts ()

let use = Endpoint.use
let use_matched = Endpoint.use_matched
let prepend = Endpoint.prepend
let pipe = Endpoint.pipe
let pipe_matched = Endpoint.pipe_matched
let get = Endpoint.get
let post = Endpoint.post
let put = Endpoint.put
let delete = Endpoint.delete
let patch = Endpoint.patch
let describe = Endpoint.describe
let form = Endpoint.form
let app = Endpoint.app

(** {1 HTTP vocabulary} *)
module Http = Http

module Headers = Headers
module Cookie = Cookie
module Mime = Mime
module Multipart = Multipart
module Csv = Csv
module Http_date = Http_date
module Http_semantics = Http_semantics
module Http_parse = Http_parse

(** {1 WebSockets & dev} *)
module Ws_channel = Ws_channel

module Dev_proto = Dev_proto

(** {1 The Eio runtime} *)
module Server = Server

module Responder = Responder
module Gzip = Gzip
module Port_plan = Port_plan
module Listener = Listener

(** {1 Routing & virtual hosts} *)
module Endpoint = Endpoint

module Host_router = Host_router
module Host_pattern = Host_pattern
module Url = Url
module Sitemap = Sitemap

(** {1 Middleware battery}

    Prebuilt paws — the lego blocks. Each [make]s a {!t}; pipe the ones you want onto an endpoint. *)

(** {2 Sessions & security} *)
module Session = Session
module Secret = Secret

module Csrf = Csrf
module Cors = Cors
module Security_headers = Security_headers
module Force_https = Force_https

(** {2 Authentication} *)
module Basic_auth = Basic_auth

module Bearer_auth = Bearer_auth
module Webhook = Webhook

(** {2 Traffic shaping & limits} *)
module Rate_limit = Rate_limit

module Body_limit = Body_limit

(** {2 Observability} *)

(* the structured per-request event — the shared vocabulary the logger/metrics/dev-wire all speak;
   captured once by the server (see [Server.run ~on_access]) *)
module Access = Access
module Logger = Logger

module Request_id = Request_id
module Metrics = Metrics
module Response_time = Response_time

(** {2 Request hygiene} — normalize the request before it reaches a route *)
module Method_override = Method_override

module Normalize_path = Normalize_path
module Trusted_proxy = Trusted_proxy
module Accepts = Accepts
module Ip_filter = Ip_filter
module Ip = Ip

(** {2 Response shaping & assets} *)
module Static = Static

module Cache_control = Cache_control
module Set_header = Set_header
module Status_pages = Status_pages

(** {2 Operations} *)
module Health = Health

(** {1 Server-Sent Events} *)
module Sse = Sse

(** {1 WebSockets} *)
module Ws = Ws

module Websocket = Websocket

(** {1 TLS & automatic HTTPS} *)
module Tls_termination = Tls_termination

module Sni = Sni
module Https = Https
module Cert_store = Cert_store
module Acme = Acme
module Dial = Dial
module Https_client = Https_client

(** One order of a certificate, which {!Acme} makes when there is a need. *)
module Acme_client = Acme_client

(** {1 Dev} *)
module Livereload = Livereload
