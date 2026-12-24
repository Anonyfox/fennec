(* The native I/O shell — a compact HTTP/1.1 + WebSocket server over Eio (no
   cohttp, no Lwt). It parses requests, runs each Endpoint's paw pipeline
   ([Pipeline.run_conn]), writes the HTTP response (or performs the RFC 6455 upgrade
   when a paw requested one), and dispatches across endpoints by Host + port. The
   only non-portable part of the framework. Framing lives in [Ws]. *)

module CH = Http

type parsed = {
  meth : string;
  target : string;
  version : string; (* "HTTP/1.0" | "HTTP/1.1" | … *)
  headers : (string * string) list;
  body : string;
}

(* Request limits. The Buf_read max_size bounds total buffered bytes; these add
   semantic caps so a hostile request gets a clean 4xx, not a silent desync. *)
let max_body_size = 8 * 1024 * 1024 (* 8 MiB request body *)

(* outcome of parsing one request off the connection *)
type request_result =
  | Req of parsed
  | Conn_eof (* clean end of stream — no (more) requests *)
  | Bad_request of string (* malformed — answer 400 and close *)
  | Too_large of string (* body/headers over a limit — answer 413 and close *)
  | Too_slow of string (* the rest of it does not come — answer 408 and close *)

(* case-insensitive lookup via {!Headers} — allocation-free compare (no lowercased copy of the key
   per call), and independent of how the parsed keys are cased *)
let header h k = Headers.get h k

(* does [hay] contain [needle]? (small, no regex) *)
let contains hay needle =
  let nh = String.length hay and nn = String.length needle in
  let rec go i = i + nn <= nh && (String.sub hay i nn = needle || go (i + 1)) in
  nn = 0 || go 0

(* So much of a body has to come within the timeout, whatever its size: half a kilobyte in a second, which the worst of connections
   does. Who sends a byte now and then holds nobody's place for long. *)
let pace = 16 * 1024

exception Refused of request_result

(* [n] bytes are there. What is there already arms no timer. *)
let rec wait_for ~timeout r n =
  let there = Eio.Buf_read.buffered_bytes r in
  if there < n then begin
    Eio.Time.Timeout.run_exn timeout (fun () -> Eio.Buf_read.ensure r (min n (there + pace)));
    wait_for ~timeout r n
  end

(* A Transfer-Encoding: chunked body: each chunk is "<hex-size>[;ext]\r\n<bytes>\r\n", and one of size 0 ends it, then optional
   trailers up to a blank line. What stands behind a size is passed over, but a line ends with CR LF and has no control characters:
   whoever sees its end elsewhere takes other bytes for the next request. *)
let read_chunked ~timeout r =
  let body = Buffer.create 4096 in
  let bad what = raise (Refused (Bad_request what)) in
  let is_hex = function '0' .. '9' | 'a' .. 'f' | 'A' .. 'F' -> true | _ -> false in
  let line () =
    let text = Eio.Buf_read.take_while (fun c -> c = '\t' || (c >= ' ' && c <> '\127')) r in
    match Eio.Buf_read.string "\r\n" r with () -> text | exception Failure _ -> bad "a chunk that does not end where it should"
  in
  let size line =
    let rec digits i = if i < String.length line && is_hex line.[i] then digits (i + 1) else i in
    let hex = String.sub line 0 (digits 0) in
    let more = String.sub line (String.length hex) (String.length line - String.length hex) in
    match if more = "" || String.starts_with ~prefix:";" (String.trim more) then int_of_string_opt ("0x" ^ hex) else None with
    | Some n when n < 0 || n > max_body_size - Buffer.length body -> raise (Refused (Too_large "chunked body too large"))
    | Some n -> n
    | None -> bad "bad chunk size"
  in
  let rec trailers () = if line () <> "" then trailers () in
  (* until [goal] bytes are there, or all; [left] of a chunk are still to come *)
  let rec read ~goal left =
    if Buffer.length body >= goal then Some left
    else if left = 0 then match size (line ()) with 0 -> trailers (); None | n -> read ~goal n
    else begin
      let n = min left (goal - Buffer.length body) in
      Buffer.add_string body (Eio.Buf_read.take n r);
      if n = left && line () <> "" then bad "chunk longer than its size";
      read ~goal (left - n)
    end
  in
  let rec go left =
    match Eio.Time.Timeout.run_exn timeout (fun () -> read ~goal:(Buffer.length body + pace) left) with
    | Some left -> go left
    | None -> Buffer.contents body
  in
  go 0

(* How the end of the body is told. A proxy before this server that sees it at another place takes the rest of the body for the next
   request, or the other way round (request smuggling). So what could be read in two ways is refused. *)
let framing ~version headers =
  let bad what = raise (Refused (Bad_request what)) in
  match (Headers.get_all headers "transfer-encoding", Headers.get_all headers "content-length") with
  | [], [] -> `Length 0
  | [], [ v ] when v <> "" && String.for_all (function '0' .. '9' -> true | _ -> false) v -> (
    match int_of_string_opt v with Some n when n <= max_body_size -> `Length n | _ -> raise (Refused (Too_large "request body too large")))
  | [], [ _ ] -> bad "invalid content-length"
  | [], _ -> bad "more than one content-length"
  | [ v ], [] when Headers.ci_equal v "chunked" && version <> "HTTP/1.0" -> `Chunks
  | _, [] -> bad "unknown transfer-encoding"
  | _, _ -> bad "content-length with transfer-encoding"

(* It says which app a request is for, so there is one (RFC 9112 §3.2). Before HTTP/1.1 nobody had to say it. *)
let check_host ~version headers =
  match Headers.get_all headers "host" with
  | [ _ ] -> ()
  | [] when version = "HTTP/1.0" -> ()
  | [] -> raise (Refused (Bad_request "no host"))
  | _ -> raise (Refused (Bad_request "more than one host"))

(* The app would see an empty form, and whoever has sent it would look for the mistake there. *)
let check_form headers =
  match header headers "content-type" with
  | Some v when Multipart.is_form v && Multipart.boundary_of_content_type v = None ->
    raise (Refused (Bad_request "multipart/form-data without a boundary of 1 to 70 characters"))
  | _ -> ()

(* a request line + headers larger than this is rejected *)
let max_head_size = 64 * 1024

(* [continue] is invoked just before the body is read, to honour Expect: 100-continue. [out] is a
   per-connection scratch int array (reused across requests, so parsing the head allocates nothing
   beyond the materialized strings). The head is scanned by the hand-crafted C parser ({!Http_parse});
   the body is read here. The next request may take [timeout] to begin, its whole head as long once
   more, and its body as long for each [pace] of it. What is there already arms no timer, so a
   fully-buffered / pipelined request never does. *)
let read_request ~(continue : unit -> unit) ~(timeout : Eio.Time.Timeout.t) (r : Eio.Buf_read.t) (out : int array) : request_result =
  let parse () =
    let cs = Eio.Buf_read.peek r in
    let n = Http_parse.parse cs.Cstruct.buffer cs.Cstruct.off cs.Cstruct.len out Http_parse.max_headers in
    if n >= 0 then `Head (cs, n)
    else if n = Http_parse.malformed then `Bad
    else if n = Http_parse.too_many || cs.Cstruct.len >= max_head_size (* incomplete but already oversized *) then `Too_large
    else `More cs.Cstruct.len
  in
  let rec rest () = match parse () with `More n -> Eio.Buf_read.ensure r (n + 1); rest () | (`Head _ | `Bad | `Too_large) as head -> head in
  let rec head () =
    match parse () with
    | `More 0 -> (
      (* idle: the client may never want anything any more *)
      match Eio.Time.Timeout.run_exn timeout (fun () -> Eio.Buf_read.ensure r 1) with
      | () -> head ()
      | exception (End_of_file | Eio.Time.Timeout) -> `Eof)
    | `More _ -> (
      match Eio.Time.Timeout.run_exn timeout rest with
      | head -> head
      | exception Eio.Time.Timeout -> `Slow
      | exception (End_of_file | Eio.Buf_read.Buffer_limit_exceeded) -> `Bad)
    | (`Head _ | `Bad | `Too_large) as head -> head
  in
  match head () with
  | `Eof -> Conn_eof
  | `Bad -> Bad_request "malformed request head"
  | `Too_large -> Too_large "request head too large"
  | `Slow -> Too_slow "the request head does not come to an end"
  | `Head (cs, n) ->
    let buf = cs.Cstruct.buffer in
    let sub off len = Bigstringaf.substring buf ~off ~len in
    (* materialize from the C-provided offsets while [cs] is still valid (before consume); no
       per-header trim/lowercase — the C parser already trims OWS, and lookups are case-insensitive *)
    let meth = sub out.(0) out.(1) and target = sub out.(2) out.(3) and version = sub out.(4) out.(5) in
    let rec build i acc = if i < 0 then acc else let o = 7 + (4 * i) in build (i - 1) ((sub out.(o) out.(o + 1), sub out.(o + 2) out.(o + 3)) :: acc) in
    let hs = build (out.(6) - 1) [] in
    Eio.Buf_read.consume r n;
    match
      check_host ~version hs;
      let framing = framing ~version hs in
      if framing <> `Length 0 then check_form hs;
      (match header hs "expect" with Some v when contains (String.lowercase_ascii v) "100-continue" -> continue () | _ -> ());
      match framing with
      | `Chunks -> read_chunked ~timeout r
      | `Length 0 -> ""
      | `Length n -> wait_for ~timeout r n; Eio.Buf_read.take n r
    with
    | body -> Req { meth; target; version; headers = hs; body }
    | exception Refused why -> why
    | exception Eio.Time.Timeout -> Too_slow "the request body does not come"
    | exception (End_of_file | Eio.Buf_read.Buffer_limit_exceeded) -> Bad_request "truncated body"

let to_request ~scheme ~remote_ip (p : parsed) : CH.request =
  let named, path, query_string = CH.split_target p.target in
  let host = Host_pattern.normalize (match named with Some host -> host | None -> Option.value (header p.headers "host") ~default:"") in
  CH.make_request ~meth:(CH.meth_of_string p.meth) ~path ~query_string ~headers:p.headers
    ~body:p.body ~host ~scheme ~remote_ip ~version:p.version ()

let is_ws_upgrade (p : parsed) =
  match header p.headers "upgrade" with
  | Some v -> contains (String.lowercase_ascii v) "websocket"
  | None -> false

(* What the client offers (RFC 7692 §7.1), and what it is told. It has to begin each of its messages anew, which spares us an inflater
   for every connection. We do so if it wants that. One that has room only for a smaller window gets nothing compressed. *)
let ws_compressed = function
  | Some offer when contains offer "permessage-deflate" && (not (contains offer "server_max_window_bits")) && !Deflate.enabled ->
    if contains offer "server_no_context_takeover" then (`Each, "permessage-deflate; server_no_context_takeover; client_no_context_takeover")
    else (`Together, "permessage-deflate; client_no_context_takeover")
  | _ -> (`No, "")

let%test "a websocket is compressed as the client can take it" =
  let answer offer = ws_compressed (Some offer) in
  answer "permessage-deflate; client_max_window_bits" = (`Together, "permessage-deflate; client_no_context_takeover")
  && fst (answer "permessage-deflate; server_no_context_takeover") = `Each
  && contains (snd (answer "permessage-deflate; server_no_context_takeover")) "server_no_context_takeover"
  && answer "permessage-deflate; server_max_window_bits=10" = (`No, "")
  && ws_compressed (Some "x-webkit-deflate-frame") = (`No, "")
  && ws_compressed None = (`No, "")

let ws_handshake (w : Eio.Buf_write.t) (p : parsed) =
  let key = match header p.headers "sec-websocket-key" with Some k -> k | None -> "" in
  let compressed, agreed = ws_compressed (header p.headers "sec-websocket-extensions") in
  let ext = if agreed = "" then "" else "Sec-WebSocket-Extensions: " ^ agreed ^ "\r\n" in
  Eio.Buf_write.string w
    ("HTTP/1.1 101 Switching Protocols\r\nUpgrade: websocket\r\nConnection: Upgrade\r\n\
      Sec-WebSocket-Accept: " ^ Ws.accept_key key ^ "\r\n" ^ ext ^ "\r\n");
  Eio.Buf_write.flush w;
  compressed

(* keep-alive decision honoring the protocol version (RFC 7230 §6.3):
   - HTTP/1.1 defaults to keep-alive unless "Connection: close"
   - HTTP/1.0 defaults to close unless "Connection: keep-alive" *)
let want_keep_alive (p : parsed) : bool =
  let conn = Option.map String.lowercase_ascii (header p.headers "connection") in
  let is_11 = p.version = "HTTP/1.1" in
  match conn with
  | Some v when contains v "close" -> false
  | Some v when contains v "keep-alive" -> true
  | _ -> is_11

module Conn = Conn
module Headers = Headers

(* ---- unified error funnel ----
   ALL request-scoped errors flow through ONE function so the developer has a single place to
   customize error rendering (JSON vs HTML, request IDs, branded pages). The default renders
   plain text; the user overrides via [~on_error] on [Fennec.serve]. *)

type request_error =
  | Handler_exception of exn * CH.request
  | Handler_timeout of CH.request
  | No_route of CH.request
  | Method_not_allowed of CH.request * CH.meth list (* the path exists but not for this method; the methods it DOES serve *)

(* The [Allow] header value for a path's declared methods: HEAD is added whenever GET is served (a GET
   route answers HEAD), OPTIONS is always present (we auto-answer it), and the list is emitted in a
   stable canonical order with any non-standard methods last. *)
let allow_header (declared : CH.meth list) : string =
  let has m = List.mem m declared in
  let std = List.filter (fun m -> has m || (m = CH.HEAD && has CH.GET) || m = CH.OPTIONS) [ CH.GET; CH.HEAD; CH.POST; CH.PUT; CH.PATCH; CH.DELETE; CH.OPTIONS ] in
  let others = List.filter (function CH.Other _ -> true | _ -> false) declared in
  String.concat ", " (List.map CH.string_of_meth (std @ others))

(* ──── read_request ──── *)

let parse_ ?(continue = fun () -> ()) s = read_request ~continue ~timeout:Eio.Time.Timeout.none (Eio.Buf_read.of_string s) (Http_parse.make_out ())
let body_of_ = function Req p -> Some p.body | _ -> None
let is_bad_ = function Bad_request _ -> true | _ -> false

let%test "GET no body"               = body_of_ (parse_ "GET / HTTP/1.1\r\nHost: a\r\n\r\n") = Some ""
let%test "content-length body"       = body_of_ (parse_ "POST /x HTTP/1.1\r\nHost: a\r\nContent-Length: 5\r\n\r\nHello") = Some "Hello"
let%test "chunked body decoded"      = body_of_ (parse_ "POST /x HTTP/1.1\r\nHost: a\r\nTransfer-Encoding: chunked\r\n\r\n5\r\nHello\r\n6\r\n World\r\n0\r\n\r\n") = Some "Hello World"
let%test "chunk extension tolerated" = body_of_ (parse_ "POST /x HTTP/1.1\r\nHost: a\r\nTransfer-Encoding: chunked\r\n\r\n3;x=1\r\nabc\r\n0\r\n\r\n") = Some "abc"
let%test "CL + TE rejected as smuggling" = is_bad_ (parse_ "POST /x HTTP/1.1\r\nHost: a\r\nContent-Length: 5\r\nTransfer-Encoding: chunked\r\n\r\nHello")
let%test_unit "100-continue triggers callback" =
  let called = ref false in
  let _ = parse_ ~continue:(fun () -> called := true) "POST /x HTTP/1.1\r\nHost: a\r\nExpect: 100-continue\r\nContent-Length: 2\r\n\r\nhi" in
  Hunt_unit.check "called" !called
let%test_unit "no Expect: callback not called" =
  let called = ref false in
  let _ = parse_ ~continue:(fun () -> called := true) "GET / HTTP/1.1\r\nHost: a\r\n\r\n" in
  Hunt_unit.check "not called" (not !called)
let%test "malformed request line"    = is_bad_ (parse_ "GARBAGE\r\n\r\n")

let%test_unit "what a proxy could read in another way is refused" =
  let body headers rest = parse_ ("POST /x HTTP/1.1\r\nHost: a\r\n" ^ headers ^ "\r\n\r\n" ^ rest) in
  let refused what headers rest = Hunt_unit.check what (is_bad_ (body headers rest)) in
  let chunked = "Transfer-Encoding: chunked" in
  Hunt_unit.check "a length and chunks are fine" (body_of_ (body "Content-Length: 05" "Hello") = Some "Hello" && body_of_ (body chunked "5\r\nHello\r\n0\r\n\r\n") = Some "Hello");
  refused "two lengths" "Content-Length: 5\r\nContent-Length: 0" "Hello";
  refused "the same one twice" "Content-Length: 5\r\nContent-Length: 5" "Hello";
  refused "two encodings" (chunked ^ "\r\nTransfer-Encoding: identity") "5\r\nHello\r\n0\r\n\r\n";
  refused "a blank before the colon" "Content-Length : 5" "Hello";
  Hunt_unit.check "chunks before HTTP/1.1" (is_bad_ (parse_ ("POST /x HTTP/1.0\r\n" ^ chunked ^ "\r\n\r\n0\r\n\r\n")));
  List.iter (fun v -> refused ("a length of " ^ v) ("Content-Length: " ^ v) "Hello") [ "+5"; "0x5"; "1_0"; "5, 5"; "-1" ];
  List.iter (fun v -> refused ("an encoding " ^ v) ("Transfer-Encoding: " ^ v) "5\r\nHello\r\n0\r\n\r\n") [ "xchunked"; "gzip, chunked"; "identity" ];
  List.iter (fun v -> refused ("a chunk of " ^ v) chunked (v ^ "\r\nHello\r\n0\r\n\r\n")) [ "0_5"; "0x5"; "-5"; "+5"; " 5"; "5 "; ""; "3"; "10000000000000005"; "5;a\nb"; "5;a\rb"; "5;\000" ];
  List.iter (fun (what, chunks) -> refused what chunked chunks)
    [ ("a size that ends with LF alone", "5\nHello\r\n0\r\n\r\n"); ("a chunk that does", "5\r\nHello\n0\r\n\r\n"); ("one that ends with something else", "5\r\nHelloXX0\r\n\r\n");
      ("an end that does", "5\r\nHello\r\n0\n\n"); ("a line behind it that does", "5\r\nHello\r\n0\r\nSum: 1\nX: 2\r\n\r\n") ];
  Hunt_unit.check "what is said beside a size, and behind the last" (body_of_ (body chunked "5 ; a=\"b c\"\r\nHello\r\n0;z\r\nSum: 1\r\n\r\n") = Some "Hello");
  refused "one that is cut short" chunked "5\r\nHel";
  Hunt_unit.check "too much" (match (body "Content-Length: 99999999999999999999" "", body chunked "7fffffffffffffff\r\n") with Too_large _, Too_large _ -> true | _ -> false)

let%test_unit "a form in parts says what stands between them" =
  let form ?(body = "x") boundary = parse_ (Printf.sprintf "POST /x HTTP/1.1\r\nHost: a\r\nContent-Type: Multipart/Form-Data%s\r\nContent-Length: %d\r\n\r\n%s" boundary (String.length body) body) in
  Hunt_unit.check "seventy characters" (body_of_ (form ("; boundary=" ^ String.make 70 'a')) = Some "x");
  Hunt_unit.check "more" (is_bad_ (form ("; boundary=" ^ String.make 71 'a')));
  Hunt_unit.check "none" (is_bad_ (form ""));
  Hunt_unit.check "none, and nothing was sent" (body_of_ (form ~body:"" "") = Some "")

let%test_unit "a request says which host it is for, and once" =
  let ask version hosts = parse_ ("GET / " ^ version ^ "\r\n" ^ String.concat "" (List.map (Printf.sprintf "Host: %s\r\n") hosts) ^ "\r\n") in
  Hunt_unit.check "one" (body_of_ (ask "HTTP/1.1" [ "a" ]) = Some "");
  Hunt_unit.check "none" (is_bad_ (ask "HTTP/1.1" []));
  Hunt_unit.check "two" (is_bad_ (ask "HTTP/1.1" [ "a"; "b" ]) && is_bad_ (ask "HTTP/1.0" [ "a"; "a" ]));
  Hunt_unit.check "none before HTTP/1.1" (body_of_ (ask "HTTP/1.0" []) = Some "")

(* what is read of a client that sends each part so many seconds after the one before, and then nothing more; and when, with a timeout
   of thirty seconds *)
let%fixture sent_ parts =
  Fast_clock.run @@ fun ~timeout ~sleep ~now ->
  let module Client = struct
    type t = (float * string) list ref
    let read_methods = []
    let single_read parts into =
      match !parts with
      | [] -> Eio.Fiber.await_cancel ()
      | (seconds, part) :: rest ->
        sleep seconds;
        let n = min (String.length part) (Cstruct.length into) in
        Cstruct.blit_from_string part 0 into 0 n;
        parts := if n = String.length part then rest else (0., String.sub part n (String.length part - n)) :: rest;
        n
  end in
  let r = Eio.Buf_read.of_flow (Eio.Resource.T (ref parts, Eio.Flow.Pi.source (module Client))) ~max_size:(16 * 1024 * 1024) in
  let request = read_request ~continue:ignore ~timeout:(timeout 30.) r (Http_parse.make_out ()) in
  let what = match request with Req p -> `Request (String.length p.body) | Conn_eof -> `End | Too_slow _ -> `Too_slow | Bad_request _ | Too_large _ -> `Bad in
  (what, now ())

let%fixture every_ seconds part n = List.init n (fun _ -> (seconds, part))
let%fixture post_ headers = (0., "POST /x HTTP/1.1\r\nHost: a\r\n" ^ headers ^ "\r\n\r\n")

let%test "one that says nothing is let go without a word" = sent_ [] = (`End, 30.)
let%test "a request may begin late, and still has time for its head" = sent_ [ (29., "GET / HTTP/1.1\r\n"); (29., "Host: a\r\n\r\n") ] = (`Request 0, 58.)
let%test "a head that comes letter by letter gets no longer than one that does not come" = sent_ ((0., "GET /") :: every_ 1. "a" 100) = (`Too_slow, 30.)
let%test "a large body may take as long as it does while it goes on" = sent_ (post_ "Content-Length: 1000000" :: every_ 25. (String.make 20_000 'x') 50) = (`Request 1_000_000, 1250.)
let%test "one that trickles is not waited for" = sent_ (post_ "Content-Length: 1000000" :: every_ 1. "xxxx" 1000) = (`Too_slow, 30.)
let%test "nor one that does not come" = sent_ [ post_ "Content-Length: 5" ] = (`Too_slow, 30.)
let%test "chunks may take as long while they go on" =
  sent_ ((post_ "Transfer-Encoding: chunked" :: every_ 25. ("4e20\r\n" ^ String.make 20_000 'x' ^ "\r\n") 50) @ [ (0., "0\r\n\r\n") ]) = (`Request 1_000_000, 1250.)
let%test "small ones that trickle are not waited for" = sent_ (post_ "Transfer-Encoding: chunked" :: every_ 1. "1\r\nx\r\n" 1000) = (`Too_slow, 30.)

(* a diagnostic line on stderr, written in ONE operation: requests fail on every domain at once, and
   [Printf.eprintf] writes each piece of its format separately, so two lines could interleave *)
let report fmt = Printf.ksprintf (fun line -> prerr_string (line ^ "\n"); flush stderr) fmt

let default_on_error : request_error -> CH.response = function
  | Handler_exception _ -> CH.text ~status:500 "Internal Server Error"
  | Handler_timeout _ -> CH.text ~status:503 "Service Unavailable"
  | No_route _ -> CH.text ~status:404 "Not Found"
  | Method_not_allowed (_, allowed) -> { (CH.text ~status:405 "Method Not Allowed") with CH.headers = [ ("allow", allow_header allowed) ] }

(* A drop-in [~on_error] that renders framework errors (404/405/500/503) as JSON instead of plain text
   — for an API: [Paw.serve ~on_error:Server.json_on_error apps]. The 405 keeps its [Allow] header. paw
   carries no JSON library (prod-lean), so we hand-roll; the bodies are framework constants, but a tiny
   escaper keeps it correct if a message ever carries a quote. *)
let json_escape s =
  let buf = Buffer.create (String.length s + 2) in
  String.iter (fun c -> match c with '"' -> Buffer.add_string buf {|\"|} | '\\' -> Buffer.add_string buf {|\\|} | '\n' -> Buffer.add_string buf {|\n|} | '\r' -> Buffer.add_string buf {|\r|} | '\t' -> Buffer.add_string buf {|\t|} | c when Char.code c < 0x20 -> Buffer.add_string buf (Printf.sprintf {|\u%04x|} (Char.code c)) | c -> Buffer.add_char buf c) s;
  Buffer.contents buf

let json_error ?(extra_headers = []) ~status msg =
  { CH.status; headers = ("content-type", "application/json; charset=utf-8") :: extra_headers; body = Printf.sprintf {|{"error":"%s","status":%d}|} (json_escape msg) status }

let json_on_error : request_error -> CH.response = function
  | Handler_exception _ -> json_error ~status:500 "Internal Server Error"
  | Handler_timeout _ -> json_error ~status:503 "Service Unavailable"
  | No_route _ -> json_error ~status:404 "Not Found"
  | Method_not_allowed (_, allowed) -> json_error ~status:405 "Method Not Allowed" ~extra_headers:[ ("allow", allow_header allowed) ]

(* ──── json_on_error ──── *)

let jreq_ = CH.make_request ~meth:CH.GET ~path:"/" ()
let%test "json_escape: quote + backslash" = json_escape {|a"b\c|} = {|a\"b\\c|}
let%test "json_on_error: 404 is JSON" =
  let r = json_on_error (No_route jreq_) in
  r.CH.status = 404 && contains r.CH.body {|"error":"Not Found"|} && contains r.CH.body {|"status":404|} && Headers.get r.CH.headers "content-type" = Some "application/json; charset=utf-8"
let%test "json_on_error: 405 stays JSON and keeps Allow" =
  let r = json_on_error (Method_not_allowed (jreq_, [ CH.GET ])) in
  r.CH.status = 405 && Headers.get r.CH.headers "allow" = Some "GET, HEAD, OPTIONS" && contains r.CH.body {|"status":405|}

(* No endpoint answered. [allowed] is the set of methods the path is declared for, unioned across every
   endpoint on the host (empty ⇒ the path doesn't exist). A non-empty set means the request used the
   WRONG method: an OPTIONS probe with no explicit handler gets an automatic 204 + Allow, anything else
   gets a 405 + Allow. Only an empty set is a genuine 404. The Allow header is guaranteed present on the
   405 even when a custom [on_error] renders its own body and forgets it. *)
let resolve_miss ~on_error (req : CH.request) (allowed : CH.meth list) : CH.response =
  match allowed with
  | [] -> on_error (No_route req)
  | _ when req.CH.meth = CH.OPTIONS -> { CH.status = 204; headers = [ ("allow", allow_header allowed) ]; body = "" }
  | _ -> let r = on_error (Method_not_allowed (req, allowed)) in if Headers.mem r.CH.headers "allow" then r else { r with CH.headers = ("allow", allow_header allowed) :: r.CH.headers }

(* ──── allow_header / resolve_miss ──── *)

let amiss_ ?(meth = CH.GET) allowed = resolve_miss ~on_error:default_on_error (CH.make_request ~meth ~path:"/x" ()) allowed
let%test "allow_header adds HEAD for GET and always OPTIONS, canonical order" = allow_header [ CH.POST; CH.GET ] = "GET, HEAD, POST, OPTIONS"
let%test "allow_header: a lone POST gains OPTIONS but not HEAD" = allow_header [ CH.POST ] = "POST, OPTIONS"
let%test "empty allowed → 404 (path absent)" = (amiss_ []).CH.status = 404
let%test "wrong method on an existing path → 405" = (amiss_ ~meth:CH.DELETE [ CH.GET; CH.POST ]).CH.status = 405
let%test "405 carries the Allow header" = Headers.get (amiss_ ~meth:CH.DELETE [ CH.GET ]).CH.headers "allow" = Some "GET, HEAD, OPTIONS"
let%test "OPTIONS on an existing path → automatic 204 + Allow" =
  let r = amiss_ ~meth:CH.OPTIONS [ CH.GET; CH.POST ] in
  r.CH.status = 204 && Headers.get r.CH.headers "allow" = Some "GET, HEAD, POST, OPTIONS"
let%test "OPTIONS on an absent path is still a 404" = (amiss_ ~meth:CH.OPTIONS []).CH.status = 404
let%test_unit "a custom on_error 405 is backstopped with Allow" =
  let on_error = function Method_not_allowed _ -> CH.text ~status:405 "nope" | e -> default_on_error e in
  let r = resolve_miss ~on_error (CH.make_request ~meth:CH.PUT ~path:"/x" ()) [ CH.GET ] in
  Hunt_unit.check "body is the custom one" (r.CH.body = "nope");
  Hunt_unit.check "Allow stamped by the server" (Headers.get r.CH.headers "allow" = Some "GET, HEAD, OPTIONS")

(* Run a handler under a per-request deadline. On timeout, Eio CANCELS the whole handler
   fiber tree — including any sub-fibers it forked (parallel fetches) and their in-flight
   IO. A thrown exception is caught. Both flow to the error funnel. (It bounds the handler's
   logic; a streamed body — send_chunked/SSE — is produced afterwards, so SSE isn't cut.) *)
let run_handler ~clock ~timeout ~on_error (handler : Pipeline.t) (req : CH.request) : Conn.t =
  let conn = Conn.make req in
  let failed error what =
    let answer = on_error what in
    (* some exceptions the app answers as a refusal, a 404 or 403: these are no failures *)
    let error = if answer.CH.status >= 500 then Some error else None in
    (* the access log tells a failure; without one it is told here, so that none is silent *)
    if Conn.access_sink conn = None then Option.iter (report "fennec: %s %s: %s" (CH.string_of_meth req.CH.meth) req.CH.path) error;
    Conn.fail conn ?error answer
  in
  let attempt () =
    match handler conn with
    | conn -> Ok conn
    | exception exn ->
      let backtrace = Printexc.get_raw_backtrace () in
      Eio.Fiber.check (); (* it is no failure of the handler that the connection is over *)
      Error (`Exn (exn, backtrace))
  in
  (* arming an Eio timer + cancellation scope per request is expensive (it dominated the profile), and
     a per-request handler deadline only catches a handler stuck on a slow Eio op — so it is OPT-IN
     ([timeout] <= 0 ⇒ skip it; handlers bound their own slow upstream calls when needed). Slowloris
     is still defended at the read layer (see [loop]). *)
  match (if timeout <= 0. then attempt () else Eio.Time.with_timeout clock timeout attempt) with
  | Ok conn -> conn
  | Error `Timeout -> failed "handler timeout" (Handler_timeout req)
  | Error (`Exn (exn, backtrace)) -> failed (Access.failure exn backtrace) (Handler_exception (exn, req))

(* ──── run_handler ──── *)

let status_of_ c = match Conn.resp c with Some r -> r.CH.status | None -> 0
let req_ = CH.make_request ~meth:CH.GET ~path:"/" ()

let%test "normal handler → 200" =
  Eio_main.run @@ fun env ->
  status_of_ (run_handler ~clock:(Eio.Stdenv.clock env) ~on_error:default_on_error ~timeout:1.0 (fun c -> Conn.text c "ok") req_) = 200

let%test "hung handler → 503 [budget 250ms: waits out its 50 ms deadline]" =
  Eio_main.run @@ fun env ->
  status_of_ (run_handler ~clock:(Eio.Stdenv.clock env) ~on_error:default_on_error ~timeout:0.05 (fun _ -> Eio.Fiber.await_cancel ()) req_) = 503

let%test "throwing handler → 500" =
  Eio_main.run @@ fun env ->
  status_of_ (run_handler ~clock:(Eio.Stdenv.clock env) ~on_error:default_on_error ~timeout:1.0 (fun _ -> failwith "boom") req_) = 500

let%test_unit "a failed request keeps what the paws around its handler set up, and nothing that it had prepared itself" =
  Eio_main.run @@ fun env ->
  let logger c = Conn.before_send (Conn.request_access_log c ignore) (fun r -> { r with CH.headers = ("x-paw", "1") :: r.CH.headers }) in
  let handler c = ignore (Conn.set_header (logger c) "x-own" "1"); failwith "boom" in
  let c = run_handler ~clock:(Eio.Stdenv.clock env) ~on_error:default_on_error ~timeout:1.0 handler req_ in
  let sent = Headers.get (Conn.apply_before_send c (Option.get (Conn.resp c))).CH.headers in
  Hunt_unit.check "it is logged, with its reason" (Conn.access_sink c <> None && Conn.error c = Some {|Failure("boom")|});
  Hunt_unit.check "a paw's header is there, the handler's is not" (sent "x-paw" = Some "1" && sent "x-own" = None);
  Hunt_unit.check "nobody caches it" (sent "cache-control" = Some "no-store");
  let refuse = function Handler_exception _ -> CH.text ~status:404 "Not here" | e -> default_on_error e in
  let c = run_handler ~clock:(Eio.Stdenv.clock env) ~on_error:refuse ~timeout:1.0 handler req_ in
  Hunt_unit.check "a refusal is an answer, not a failure" (status_of_ c = 404 && Conn.error c = None)

let%test_unit "sub-fibers cancelled at deadline [budget 250ms: waits out its deadline]" =
  Eio_main.run @@ fun env ->
  let clock = Eio.Stdenv.clock env in
  let t0 = Eio.Time.now clock in
  let c = run_handler ~clock ~on_error:default_on_error ~timeout:0.05
    (fun c -> Eio.Fiber.both (fun () -> Eio.Time.sleep clock 10.0) (fun () -> Eio.Time.sleep clock 10.0); c) req_ in
  Hunt_unit.check "returns at deadline, not after 10s" (Eio.Time.now clock -. t0 < 1.0);
  Hunt_unit.check "503" (status_of_ c = 503)

(* Answers to requests that came in one go leave together, up to this. Beyond it the client has to take some of them first: it could
   ask for thousands in the time that it takes nothing. *)
let burst = 256 * 1024

(* Answers the requests of one connection, one after the other. [resolve ~host] returns the precompiled endpoint handler(s) to try for a
   request: in prod (and on the dev gateway) it routes by Host pattern; on a dev convenience port it
   always returns that one endpoint's handler. Handlers are compiled ONCE at serve, never per request.
   [scheme] is the transport scheme — "https" when TLS was terminated in-process for this
   connection, else "http"; it becomes [Conn.scheme] so Secure cookies / force-https work over
   in-process HTTPS with no proxy. A paw pipeline may answer with an HTTP response OR a websocket
   upgrade (the ws is itself a paw). *)
(* [drain] ({!Drain}): while shutting down, every request read is counted in flight until its answer is
   written, and that answer closes its connection (the client learns it from [connection: close]). A
   connection is also counted from its accept until its FIRST request is read — a client that just
   connected is about to send one, and must not get an empty reply. Absent (a test driving one
   connection), nothing is counted. *)
let answer_requests ~sw ~peer ~now ~clock ~timeout ~request_timeout ~fs ~on_error ~(on_access : (Access.t -> unit) option) ~(drain : Drain.t option) ~scheme ~allowed ~(resolve : host:string -> Pipeline.t list) flow addr =
  (* the peer IP, computed once for the connection (all its requests share it) *)
  let remote_ip =
    match addr with `Tcp (ip, _) -> Some (Format.asprintf "%a" Eio.Net.Ipaddr.pp ip) | _ -> None
  in
  let r = Eio.Buf_read.of_flow flow ~max_size:(16 * 1024 * 1024) in
  Eio.Buf_write.with_flow flow @@ fun w ->
  (* it never became a conn, but operators still want to see many of these: a minimal event, without method and path *)
  let refuse status why =
    let resp = CH.text ~status (CH.reason_phrase status) in
    Response_writer.whole w resp ~keep_alive:false;
    Eio.Buf_write.flush w;
    match on_access with
    | Some f -> ( try f (Access.make ~meth:"" ~path:"" ~status ~dur_us:0 ~bytes:(String.length resp.body) ~ip:remote_ip ~error:(Some why) ()) with _ -> ())
    | None -> ()
  in
  (* honour Expect: 100-continue: tell the client to go ahead before we read the body *)
  let continue () = Eio.Buf_write.string w "HTTP/1.1 100 Continue\r\n\r\n"; Eio.Buf_write.flush w in
  (* per-connection scratch for the C head parser, reused across this connection's requests *)
  let out = Http_parse.make_out () in
  (* the drain bookkeeping, built once per connection (never a per-request closure) *)
  let leave () = match drain with Some d -> Drain.leave d | None -> () in
  (* once shutdown has begun, an answer closes its connection *)
  let want_keep_alive p = want_keep_alive p && not (match drain with Some d -> Drain.stopping d | None -> false) in
  (* fresh until the first request is read (or the connection ends without one) *)
  let fresh = ref (match drain with Some d -> Drain.arrive d; true | None -> false) in
  let settle_fresh () = if !fresh then (fresh := false; match drain with Some d -> Drain.depart d | None -> ()) in
  Fun.protect ~finally:settle_fresh @@ fun () ->
  let rec loop () =
    match read_request ~continue ~timeout r out with
    | Conn_eof -> ()
    | Bad_request why -> refuse 400 why
    | Too_large why -> refuse 413 why
    | Too_slow why -> refuse 408 why
    | Req p -> (
      (match drain with Some d -> Drain.enter d | None -> ());
      settle_fresh ();
      (* the answer is in flight until it is written; a websocket leaves the count BEFORE its session
         (a live channel is not a request being answered, and shutdown closes it) *)
      match answer p with
      | `Next -> leave (); loop ()
      | `Done -> leave ()
      | `Upgrade session -> leave (); session ()
      | exception e -> leave (); raise e)
  and answer p =
    begin
      (* [scheme] is the real transport: "https" when we terminated TLS in-process, else "http"; what a
         proxy in front says is up to the paws ({!Conn.over_https}). *)
      let req = to_request ~scheme ~remote_ip p in
      let host = req.CH.host in
      (* the endpoints matching this Host, most-specific-first (overlap: several may match). Try each
         on a FRESH conn (run_handler makes one from [req]); the first to ANSWER wins, a declining one
         (no route matched — its auth/matched middleware never fired, its conn discarded) falls
         through to the next. None answered / none matched → a clean 404. A handler exception becomes
         a clean 500, never a dropped connection. *)
      let rec try_each = function
        | [] -> Conn.respond (Conn.make req) (resolve_miss ~on_error req (allowed ~host ~path:req.CH.path))
        | handler :: rest ->
          let c = run_handler ~clock ~timeout:request_timeout ~on_error handler req in
          if Conn.answered c then c else try_each rest
      in
      let conn = try_each (resolve ~host) in
      (* Capture the ONE structured access event for this request and hand it to [on_access]. Called
         from each terminal path with the FINAL [status]/[bytes] — for the buffered path that is after
         {!Responder.finalize}, so [bytes] is the real post-gzip body length and [status] the final
         status (e.g. a 304). [dur_us] is read here (after the work), from the conn's single start
         stamp. Effect-isolated: a throwing sink never breaks the connection. *)
      let emit_access ?(meth = CH.string_of_meth req.CH.meth) ?(error = Conn.error conn) ~status ~bytes () =
        (* zero-cost when unused: with no [~on_access] AND no Logger sink on the conn, the event is
           never even built — a server that logs nothing pays nothing for the seam *)
        match (on_access, Conn.access_sink conn) with
        | None, None -> ()
        | oa, sink ->
          let a =
            Access.make ~meth ~path:req.CH.path ~status
              ~dur_us:(Conn.elapsed_us conn) ~bytes ~ip:(Conn.remote_ip conn) ~req_id:(Request_id.current conn)
              ~error ~version:req.CH.version ~host:req.CH.host ()
          in
          (* the generic structured seam (a metrics shipper / custom sink) AND the per-request sink the
             Logger paw installed (so a [Paw.use (Logger.make ())] line gets the accurate post-gzip
             size with no server wiring). Both effect-isolated. *)
          (match oa with Some f -> (try f a with _ -> ()) | None -> ());
          (match sink with Some f -> (try f a with _ -> ()) | None -> ())
      in
      match Conn.upgrade_handler conn with
      | Some setup when is_ws_upgrade p ->
        (* a paw requested a websocket upgrade — a long-lived ws, not a request/response, so it is
           outside the access log (it never produces a finalized HTTP response), but for a failure of
           the app's callbacks: that one is told, as a handler's is *)
        let failed exn backtrace =
          let error = Access.failure exn backtrace in
          if on_access = None && Conn.access_sink conn = None then report "fennec: WS %s: %s" req.CH.path error
          else emit_access ~meth:"WS" ~error:(Some error) ~status:500 ~bytes:0 ()
        in
        let compressed = ws_handshake w p in
        `Upgrade (fun () -> Ws_connection.serve ~sw ~clock ~came:(fun () -> Peer.came peer) ~compressed ~failed r w setup)
      | _ -> (
        let keep_alive = want_keep_alive p in
        (* buffered HTTP response: run before_send hooks (e.g. security headers), then
           finalize (compression, ETag/304, Date, Content-Length) *)
        let send ?error resp =
          (* a throwing before_send hook must not kill the connection — fall back to the
             un-hooked response *)
          let resp = try Conn.apply_before_send conn resp with _ -> resp in
          let resp = try Responder.finalize ~now:(now ()) ~req resp with _ -> resp in
          Response_writer.whole w resp ~keep_alive;
          (* AFTER finalize: status is final, body is post-gzip — the exact on-the-wire size *)
          emit_access ?error ~status:resp.CH.status ~bytes:(String.length resp.CH.body) ();
          (* Flush only when the read buffer is drained. A lone request (buffer empty, client waiting)
             flushes immediately — no added latency. A pipelined burst (more requests already buffered)
             keeps batching its responses into the write buffer, so N pipelined requests cost a handful
             of write syscalls instead of N. (Buf_write also auto-flushes when its buffer fills, and
             with_flow flushes on close, so nothing is ever stranded.) *)
          if not (keep_alive && Eio.Buf_read.buffered_bytes r > 0) || Eio.Buf_write.pending_bytes w > burst then Eio.Buf_write.flush w;
          if keep_alive then `Next else `Done
        in
        match Conn.stream conn with
        | None -> send (match Conn.resp conn with Some resp -> resp | None -> CH.text ~status:404 "404 Not Found")
        | Some stream -> (
          (* a streamed response (file / chunks): run before_send over the status+headers,
             then stream the body without buffering it (no compression/Responder pass) *)
          let skel = Conn.resp_skeleton conn in
          let resp = try Conn.apply_before_send conn skel with _ -> skel in
          let sent = ref 0 in
          let ended ?error () = emit_access ?error ~status:resp.CH.status ~bytes:!sent () in
          match Response_writer.stream w flow ~fs ~req ~resp ~keep_alive ~sent stream with
          | Whole -> ended (); if keep_alive then `Next else `Done
          | Cut error -> ended ?error:(Option.map Option.some error) (); `Done
          | Nothing None -> send (CH.text ~status:404 "Not Found")
          | Nothing (Some (e, backtrace)) -> send ~error:(Some (Access.failure e backtrace)) (on_error (Handler_exception (e, req)))
          | Refused why -> send ~error:(Some why) (CH.text ~status:404 "Not Found")
          (* the client is gone, which is how most event streams end *)
          | exception e -> ended (); raise e))
    end
  in
  loop ()

(* One connection from its beginning to its end. With [https] it begins with TLS: a client that is not up to it, wants a name that there
   is no certificate for, or does not come to an end with it is dropped. The name is in the first thing it says. *)
let handle_conn ~now ~clock ~timeout ~request_timeout ~fs ~on_error ?on_access ?drain ?https ?(allowed = fun ~host:(_ : string) ~path:(_ : string) -> []) ~resolve socket addr =
  try
    Eio.Switch.run @@ fun sw ->
    let peer = Peer.watched ~sw ~timeout socket in
    let answer ~scheme flow = answer_requests ~sw ~peer ~now ~clock ~timeout ~request_timeout ~fs ~on_error ~on_access ~drain ~scheme ~allowed ~resolve flow addr in
    match https with
    | None -> answer ~scheme:"http" (Peer.flow peer)
    | Some https -> (
      let begun () =
        let wanted = Sni.host_of_client_hello (Peer.beginning peer ~whole:Sni.is_whole) in
        Option.map (fun certificate -> Tls_eio.server_of_flow certificate (Peer.flow peer)) (Https.certificate https wanted)
      in
      match Eio.Time.Timeout.run_exn timeout begun with
      | Some flow -> answer ~scheme:"https" (flow :> Peer.socket)
      | None -> ()
      | exception (Eio.Cancel.Cancelled _ as e) -> raise e
      | exception _ -> ())
  with Peer.Gone -> ()

(* ──── in-process TLS, end to end ──── *)

(* The flagship proof: a self-signed cert terminates TLS in-process, and the very HTTPS client the
   ACME client uses round-trips a request whose handler sees [Conn.scheme = "https"]. Over a genuine
   TLS handshake on loopback — no openssl, no proxy — this locks BOTH that scheme=https propagates
   (so Secure cookies / force-https work over in-process HTTPS) AND that {!Tls_termination.self_signed}
   produces a server a real client can talk to. *)
let%fixture self_signed_ () = Tls_termination.self_signed ~hosts:[ "localhost" ] ()

let%test "in-process TLS: real handshake + the handler sees scheme=https [budget 300ms: a real TLS handshake over loopback]" =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let net = Eio.Stdenv.net env and clock = Eio.Stdenv.clock env and fs = Eio.Stdenv.fs env in
  let now () = Eio.Time.now clock in
  let timeout = Eio.Time.Timeout.seconds (Eio.Stdenv.mono_clock env) 5.0 in
  let cfg = self_signed_ () in
  (* an endpoint that simply echoes the request's scheme back as the body *)
  let ep = Endpoint.make ~name:"t" ~hosts:[ "*" ] () |> Endpoint.get "/" (fun c -> Conn.text c (Conn.scheme c)) in
  let resolve ~host:_ = [ Endpoint.handler ep ] in
  let sock = Eio.Net.listen ~sw ~reuse_addr:true ~backlog:1 net (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0)) in
  let port = match Eio.Net.listening_addr sock with `Tcp (_, p) -> p | _ -> 0 in
  Eio.Fiber.fork ~sw (fun () ->
      Eio.Net.accept_fork ~sw sock ~on_error:(fun _ -> ()) (fun flow addr ->
          handle_conn ~now ~clock ~timeout ~request_timeout:5.0 ~fs ~on_error:default_on_error ~https:(Https.from (fun _ -> Some cfg)) ~resolve flow addr));
  (* an inline TLS client to the EXACT bound loopback address — deterministic (no DNS / IPv4-vs-IPv6
     ambiguity). The accept-all authenticator stands in for "trust the dev cert". *)
  let authenticator : X509.Authenticator.t = fun ?ip:_ ~host:_ _ -> Ok None in
  let cconf = match Tls.Config.client ~authenticator () with Ok c -> c | Error (`Msg m) -> failwith m in
  let raw = Eio.Net.connect ~sw net (`Tcp (Eio.Net.Ipaddr.V4.loopback, port)) in
  let tls = Tls_eio.client_of_flow cconf raw in
  Eio.Flow.copy_string "GET / HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n" tls;
  let response = Eio.Buf_read.take_all (Eio.Buf_read.of_flow tls ~max_size:65536) in
  (* status line "HTTP/1.1 200 OK" + the handler's scheme echo as the body *)
  contains response " 200 " && String.length response >= 5 && String.sub response (String.length response - 5) 5 = "https"

let%test_unit "one that begins no TLS, or something else, is let go" =
  Eio_main.run @@ fun env ->
  let clock = Eio.Stdenv.clock env and tls = self_signed_ () in
  let https = Https.from (fun _ -> Some tls) in
  let timeout = Eio.Time.Timeout.seconds (Eio.Stdenv.mono_clock env) 0.01 in
  let says words =
    Eio.Switch.run @@ fun sw ->
    let ours, theirs = Eio_unix.Net.socketpair_stream ~sw () in
    Eio.Flow.copy_string words theirs;
    let serve () = handle_conn ~now:(fun () -> 0.) ~clock ~timeout ~request_timeout:0. ~fs:(Eio.Stdenv.fs env) ~on_error:default_on_error ~https ~resolve:(fun ~host:_ -> []) ours (`Unix "") in
    Eio.Time.with_timeout_exn clock 5. serve
  in
  says "";
  says "GET / HTTP/1.1\r\nHost: localhost\r\n\r\n"

(* ──── one request over the real connection loop ──── *)

(* what comes back for it, and what the log has of it *)
let%fixture exchange_ ~env ~ep request =
  Eio.Switch.run @@ fun sw ->
  let net = Eio.Stdenv.net env and clock = Eio.Stdenv.clock env and accesses = ref [] in
  let timeout = Eio.Time.Timeout.seconds (Eio.Stdenv.mono_clock env) 5.0 in
  let sock = Eio.Net.listen ~sw ~reuse_addr:true ~backlog:1 net (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0)) in
  let port = match Eio.Net.listening_addr sock with `Tcp (_, p) -> p | _ -> 0 in
  Eio.Fiber.fork ~sw (fun () ->
      Eio.Net.accept_fork ~sw sock ~on_error:ignore
        (handle_conn
           ~now:(fun () -> Eio.Time.now clock)
           ~clock ~timeout ~request_timeout:5.0 ~fs:(Eio.Stdenv.fs env) ~on_error:default_on_error
           ~on_access:(fun a -> accesses := a :: !accesses)
           ~allowed:(fun ~host:_ ~path -> Endpoint.allowed_methods ep ~path)
           ~resolve:(fun ~host:_ -> [ Endpoint.handler ep ])));
  let client = Eio.Net.connect ~sw net (`Tcp (Eio.Net.Ipaddr.V4.loopback, port)) in
  Eio.Flow.copy_string request client;
  let answer = Eio.Buf_read.take_all (Eio.Buf_read.of_flow client ~max_size:1_000_000) in
  (answer, !accesses)

(* ──── 405 / automatic OPTIONS ──── *)

let%fixture serve_one_ ~env ~ep request = fst (exchange_ ~env ~ep request)

(* a GET+POST endpoint, so the path exists for GET/HEAD/POST/OPTIONS but not DELETE *)
let getpost_ep_ () = Endpoint.make ~name:"t" ~hosts:[ "*" ] () |> Endpoint.get "/" (fun c -> Conn.text c "home") |> Endpoint.post "/" (fun c -> Conn.text c "made")

let%test "wire: wrong method on an existing path → 405 + Allow" =
  Eio_main.run @@ fun env ->
  let resp = serve_one_ ~env ~ep:(getpost_ep_ ()) "DELETE / HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n" in
  contains resp " 405 " && contains (String.lowercase_ascii resp) "allow:" && contains resp "GET" && contains resp "POST" && contains resp "OPTIONS"

let%test "wire: OPTIONS with no explicit handler → automatic 204 + Allow" =
  Eio_main.run @@ fun env ->
  let resp = serve_one_ ~env ~ep:(getpost_ep_ ()) "OPTIONS / HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n" in
  contains resp " 204 " && contains (String.lowercase_ascii resp) "allow:"

let%test "wire: an unknown path is still a 404" =
  Eio_main.run @@ fun env ->
  let resp = serve_one_ ~env ~ep:(getpost_ep_ ()) "DELETE /nope HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n" in
  contains resp " 404 "

(* ──── on_access: the structured event, after finalize ──── *)

let%fixture access_of_ ~env ~ep request = match exchange_ ~env ~ep request with _, access :: _ -> Some access | _, [] -> None

(* an endpoint that answers a known, large-enough body so we can assert the post-finalize byte count *)
let body_ep_ body = Endpoint.make ~name:"t" ~hosts:[ "*" ] () |> Endpoint.get "/p" (fun c -> Conn.text c body)

let%test_unit "on_access: method/path/status/bytes captured post-finalize" =
  Eio_main.run @@ fun env ->
  (* a small body (< the compress threshold) so post-finalize bytes == the body length exactly *)
  let body = "hello access" in
  match access_of_ ~env ~ep:(body_ep_ body) "GET /p HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n" with
  | None -> Hunt_unit.check "an access event was emitted" false
  | Some a ->
    Hunt_unit.check_eq "method" ~expected:"GET" ~got:a.Access.meth;
    Hunt_unit.check_eq "path" ~expected:"/p" ~got:a.Access.path;
    Hunt_unit.check "status 200" (a.Access.status = 200);
    Hunt_unit.check_eq "bytes = body length (uncompressed)" ~expected:(string_of_int (String.length body)) ~got:(string_of_int a.Access.bytes);
    Hunt_unit.check "dur_us is non-negative" (a.Access.dur_us >= 0);
    Hunt_unit.check "host carried" (a.Access.host = "localhost");
    Hunt_unit.check "no error on a 200" (a.Access.error = None)

let%test "on_access: a large body reports the POST-GZIP size (smaller than the source)" =
  Eio_main.run @@ fun env ->
  (* a highly compressible body well over the 1KB compress threshold → finalize gzips it; the event's
     bytes must reflect the compressed size, i.e. be much smaller than the source — the headline win
     (the old before_send logger could not see this number at all) *)
  let body = String.make 50_000 'a' in
  match access_of_ ~env ~ep:(body_ep_ body) "GET /p HTTP/1.1\r\nHost: localhost\r\nAccept-Encoding: gzip\r\nConnection: close\r\n\r\n" with
  | None -> false
  | Some a -> a.Access.status = 200 && a.Access.bytes > 0 && a.Access.bytes < String.length body / 10

let%test "on_access: a throwing handler is logged as a 500 with the error message" =
  Eio_main.run @@ fun env ->
  let ep = Endpoint.make ~name:"t" ~hosts:[ "*" ] () |> Endpoint.get "/boom" (fun _ -> failwith "kaboom") in
  match access_of_ ~env ~ep "GET /boom HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n" with
  | None -> false
  | Some a -> a.Access.status = 500 && (match a.Access.error with Some m -> contains m "kaboom" | None -> false)

let%test_unit "of a stream the log has what went out, and why it was cut" =
  Eio_main.run @@ fun env ->
  let ep =
    Endpoint.make ~name:"t" ~hosts:[ "*" ] ()
    |> Endpoint.get "/none" (fun c -> Conn.send_file c ~path:"/no/such/file" ())
    |> Endpoint.get "/uploads/:name" (fun c -> Conn.send_file c ~path:("/tmp/uploads/" ^ Conn.segment c "name") ())
    |> Endpoint.get "/rows" (fun c -> Conn.send_chunked c ~content_type:"text/csv" (fun emit -> emit "one,1\n"; emit "two,2\n"))
    |> Endpoint.get "/fails" (fun c -> Conn.send_chunked c ~content_type:"text/csv" (fun emit -> emit "one,1\n"; failwith "the second row"))
  in
  let get path = exchange_ ~env ~ep ("GET " ^ path ^ " HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n") in
  let has what path ~status ~bytes ~error =
    match get path with
    | answer, [ (a : Access.t) ] ->
      Hunt_unit.check what (a.status = status && contains answer (string_of_int status) && (bytes < 0 || a.bytes = bytes) && match (error, a.error) with None, None -> true | Some e, Some why -> contains why e | _ -> false)
    | _ -> Hunt_unit.check what false
  in
  has "a file that is not there" "/none" ~status:404 ~bytes:(-1) ~error:None;
  has "one out of its folder" "/uploads/..%2F..%2Fetc%2Fhosts" ~status:404 ~bytes:(-1) ~error:(Some {|does not send "/tmp/uploads/../../etc/hosts"|});
  has "all of it" "/rows" ~status:200 ~bytes:12 ~error:None;
  has "a part of it" "/fails" ~status:200 ~bytes:6 ~error:(Some "the second row")

(* ──── back-compat: the Logger PAW logs via the server even with NO ~on_access wired ──── *)

(* drive a request through an endpoint that has [Logger.make ~sink:buf ()] mounted (the SAME shape
   as the 6 call sites: [Paw.use (Paw.Logger.make ())]) and NO server-level ~on_access. The logger
   paw installs a per-conn sink; the server's emit invokes it after finalize. This proves the back-
   compat wiring: a mounted logger still produces a line, now with the size + µs, with zero server
   wiring. *)
let%test_unit "back-compat: a mounted Logger paw logs (post-finalize) with no on_access" =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let net = Eio.Stdenv.net env and clock = Eio.Stdenv.clock env and fs = Eio.Stdenv.fs env in
  let now () = Eio.Time.now clock in
  let timeout = Eio.Time.Timeout.seconds (Eio.Stdenv.mono_clock env) 5.0 in
  let buf = Buffer.create 128 in
  (* mount the logger exactly as userland does, forcing Logfmt + the test sink so the assertion is
     format-stable and capture-able *)
  let ep =
    Endpoint.make ~name:"t" ~hosts:[ "*" ] ()
    |> Endpoint.use (Logger.make ~format:Logger.Logfmt ~sink:(Buffer.add_string buf) ())
    |> Endpoint.get "/p" (fun c -> Conn.text c "hello logger")
  in
  let resolve ~host:_ = [ Endpoint.handler ep ] in
  let sock = Eio.Net.listen ~sw ~reuse_addr:true ~backlog:1 net (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0)) in
  let port = match Eio.Net.listening_addr sock with `Tcp (_, p) -> p | _ -> 0 in
  Eio.Fiber.fork ~sw (fun () ->
      Eio.Net.accept_fork ~sw sock ~on_error:(fun _ -> ()) (fun flow addr ->
          (* NOTE: no ~on_access — the only logging path is the conn sink the paw installed *)
          handle_conn ~now ~clock ~timeout ~request_timeout:5.0 ~fs ~on_error:default_on_error ~resolve flow addr));
  let raw = Eio.Net.connect ~sw net (`Tcp (Eio.Net.Ipaddr.V4.loopback, port)) in
  Eio.Flow.copy_string "GET /p HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n" raw;
  let _ = Eio.Buf_read.take_all (Eio.Buf_read.of_flow raw ~max_size:65536) in
  let out = Buffer.contents buf in
  Hunt_unit.check "the logger emitted a line" (String.length out > 0);
  Hunt_unit.check "line carries method=GET" (contains out "method=GET");
  Hunt_unit.check "line carries path=/p" (contains out "path=/p");
  Hunt_unit.check "line carries status=200" (contains out "status=200");
  Hunt_unit.check "line carries the byte count" (contains out (Printf.sprintf "bytes=%d" (String.length "hello logger")))

(* TCP_NODELAY on every accepted connection (nginx's [tcp_nodelay on]). A response can leave in
   more than one write (Buf_write hands the kernel what it has — the head, then the rest of a large
   body); with Nagle on, a write after the first waits for the peer to ACK the one before, and the
   peer DELAYS that ACK (up to ~100 ms on macOS, 40 ms on Linux) hoping to piggyback it. Measured on
   Cosmolytic, one keep-alive connection: a 3.5 KB 404 rendered in 0.48 ms (p99) arrived at p99
   62 ms. Responses are already batched into as few writes as possible, so Nagle has nothing left to
   coalesce — it only adds the stall. *)
let no_delay flow =
  match Eio_unix.Resource.fd_opt flow with
  | Some fd -> (try Eio_unix.Fd.use_exn "tcp-nodelay" fd (fun u -> Unix.setsockopt u Unix.TCP_NODELAY true) with _ -> ())
  | None -> ()

let%test "an accepted connection has TCP_NODELAY set" =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let net = Eio.Stdenv.net env in
  let sock = Eio.Net.listen ~sw ~reuse_addr:true ~backlog:1 net (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0)) in
  let port = match Eio.Net.listening_addr sock with `Tcp (_, p) -> p | _ -> 0 in
  let nodelay flow = match Eio_unix.Resource.fd_opt flow with
    | Some fd -> Eio_unix.Fd.use_exn "t" fd (fun u -> Unix.getsockopt u Unix.TCP_NODELAY) | None -> false in
  let _client = Eio.Net.connect ~sw net (`Tcp (Eio.Net.Ipaddr.V4.loopback, port)) in
  let flow, _ = Eio.Net.accept ~sw sock in
  let before = nodelay flow in
  no_delay flow;
  (not before) && nodelay flow

(* What it tells when it listens. *)
type listening = { addresses : string list; plain : string list; urls : (string * string) list }

let in_words { addresses; plain; urls } =
  let rec listed = function [] -> "" | [ one ] -> one | [ one; other ] -> one ^ " and " ^ other | one :: others -> one ^ ", " ^ listed others in
  let own address = List.exists (Dev_proto.starts_with address) [ "127."; "[::1]" ] in
  String.concat ""
    [
      "serving ";
      listed (List.map (fun (name, url) -> name ^ " at " ^ url) urls);
      (if urls = [] then "on " else ", on ");
      listed addresses;
      (if List.for_all own addresses then ", for this machine only" else "");
      (if plain = [] then "" else Printf.sprintf ". Who comes to %s with plain HTTP is sent there" (listed plain));
    ]

let%test "what a server tells: every address, in development where each endpoint is, and whether others can come" =
  in_words { addresses = [ "0.0.0.0:8080"; "[::]:8080" ]; plain = []; urls = [] } = "serving on 0.0.0.0:8080 and [::]:8080"
  && in_words { addresses = [ "0.0.0.0:443"; "[::]:443" ]; plain = [ "0.0.0.0:80"; "[::]:80" ]; urls = [] }
     = "serving on 0.0.0.0:443 and [::]:443. Who comes to 0.0.0.0:80 and [::]:80 with plain HTTP is sent there"
  && in_words { addresses = [ "127.0.0.1:8080" ]; plain = []; urls = [] } = "serving on 127.0.0.1:8080, for this machine only"
  && in_words { addresses = [ "127.0.0.1:4000"; "127.0.0.1:4001"; "127.0.0.1:4002" ]; plain = []; urls = [ ("web", "http://localhost:4001"); ("admin", "http://localhost:4002") ] }
     = "serving web at http://localhost:4001 and admin at http://localhost:4002, on 127.0.0.1:4000, 127.0.0.1:4001 and 127.0.0.1:4002, for this machine only"

(* where it listens, and at which ports: in production there is one *)
let place ~dev ~tls entries =
  let ( let* ) = Result.bind in
  let* where = Listener.of_env ~dev in
  let* base = Listener.port ~dev ~tls in
  let* plan = Port_plan.of_base ~base ~count:(if dev then List.length entries else 0) in
  Ok (where, plan)

(* in development each endpoint has a port of its own (base+1+i) beside the gateway (base) *)
let named_urls ~tls (where, plan) entries =
  let url index = Printf.sprintf "%s://%s:%d" (if tls then "https" else "http") (Listener.host where) (Port_plan.endpoint_port plan ~index) in
  List.mapi (fun i (e : Endpoint.t Host_router.entry) -> (e.Host_router.name, url i)) entries

let dev_urls ?(tls = false) router =
  let entries = Host_router.entries router in
  match place ~dev:true ~tls entries with Ok place -> named_urls ~tls place entries | Error _ -> []

(* The minor heap a server domain allocates into: 1M words (8 MB) instead of the runtime's 256K. In
   OCaml 5 every minor collection stops EVERY domain, so it costs the whole server, and the more cores
   the more often one domain's full heap halts the rest. A request allocates its page's tree and
   strings (a 90 KB page is megabytes), so 2 MB minor heaps collected several times per request.
   Measured on Cosmolytic, 10 domains, 32 connections over its 661 pages: 450–735 req/s at the default,
   1,800 at 1M words, p50 44–77 ms → 10 ms. Larger sizes gain little more and cost 8 MB per domain per
   step. An explicit [s=] in OCAMLRUNPARAM is the operator's and is kept; the size is only ever raised.
   [Gc.set] sizes only the CALLING domain's heap (a domain spawned later starts at the default), so
   each worker domain sizes its own, once, on its first connection. *)
let minor_heap_words = 1 lsl 20
let minor_heap_sized = Domain.DLS.new_key (fun () -> false)

let size_minor_heap () =
  if not (Domain.DLS.get minor_heap_sized) then begin
    Domain.DLS.set minor_heap_sized true;
    let operator_set var =
      match Sys.getenv_opt var with
      | Some p -> List.exists (fun kv -> String.length kv >= 2 && kv.[0] = 's' && kv.[1] = '=') (String.split_on_char ',' p)
      | None -> false
    in
    let g = Gc.get () in
    if not (operator_set "OCAMLRUNPARAM" || operator_set "CAMLRUNPARAM") && g.Gc.minor_heap_size < minor_heap_words then
      Gc.set { g with Gc.minor_heap_size = minor_heap_words }
  end

let%test "a server domain allocates into a 1M-word minor heap once it has sized it, on every domain" =
  Unix.putenv "OCAMLRUNPARAM" "";
  let sized () = size_minor_heap (); (Gc.get ()).Gc.minor_heap_size in
  sized () >= minor_heap_words && Domain.join (Domain.spawn sized) >= minor_heap_words

let main serve = Open_files.allow_enough (); Eio_main.run serve

let has_too_many_files = function Eio.Io (Eio.Exn.X (Eio_unix.Unix_error ((Unix.EMFILE | Unix.ENFILE), _, _)), _) -> true | _ -> false

let run ?(timeout = 30.0) ?(request_timeout = 0.0) ?(grace = 10.0) ?(max_conns = 10_000) ?parallelism ?dev ?https ?(on_error = default_on_error) ?on_access ?(on_listen = fun (_ : listening) -> ()) ~env (router : Endpoint.t Host_router.t) =
  let dev = match dev with Some d -> d | None -> Dev_proto.is_dev () in
  (* every paw keyed by the app secret resolves it now: a missing production secret fails the boot *)
  Secret.check ();
  (* worker domains for true multicore (the nginx-worker model): each handles whole connections.
     Auto — 1 in dev (deterministic; the livereload relay is shared), all cores in prod — or set
     ~parallelism / FENNEC_PARALLELISM. (Named "parallelism", not "domains", which now means hosts.) *)
  let parallelism =
    match parallelism with
    | Some n -> max 1 n
    | None -> ( match Option.bind (Sys.getenv_opt Dev_proto.env_parallelism) int_of_string_opt with Some n -> max 1 n | None -> if dev then 1 else Domain.recommended_domain_count ())
  in
  size_minor_heap ();   (* before the worker domains spawn: each takes the size it starts with *)
  let domain_mgr = Eio.Stdenv.domain_mgr env in
  let clock = Eio.Stdenv.clock env in
  let now () = Eio.Time.now clock in
  let fs = Eio.Stdenv.fs env in
  let timeout = Eio.Time.Timeout.seconds (Eio.Stdenv.mono_clock env) timeout in
  let places = Eio.Semaphore.make max_conns in
  let entries = Host_router.entries router in
  match place ~dev ~tls:(https <> None) entries with
  | Error msg -> Error (`Bad_plan msg)
  | Ok ((where, plan) as place) ->
  let exception Cannot_listen of [ `Bad_plan of string | `Port_in_use of int ] in
  (try
  (* compile EVERY endpoint's handler ONCE here — the route tables are built at boot, never per
     request — and look them up by physical identity (the same Endpoint.t objects the router returns). *)
  let compiled = List.map (fun (en : Endpoint.t Host_router.entry) -> (en.Host_router.ep, Endpoint.handler en.Host_router.ep)) entries in
  let handlers_for (eps : Endpoint.t list) : Pipeline.t list = List.filter_map (fun e -> List.assq_opt e compiled) eps in
  (* the Host-routed resolver: the precompiled handlers of every endpoint matching the Host,
     most-specific-first, with overlap handled by the dispatch (first to answer wins). *)
  let by_host ~(host : string) : Pipeline.t list = handlers_for (Host_router.route_all router ~host) in
  (* the parallel resolver consulted only AFTER every endpoint on the host declines: the methods the
     path is declared for, unioned across those endpoints, so the server can answer 405 / auto-OPTIONS
     instead of a blanket 404. Off the hot path entirely (a matched route never reaches it). *)
  let allowed_for ~(host : string) ~(path : string) : CH.meth list =
    Host_router.route_all router ~host |> List.concat_map (fun ep -> Endpoint.allowed_methods ep ~path) |> List.sort_uniq compare
  in
  (* a concrete host that matches an endpoint's first pattern, so its forced port can resolve EXACTLY
     as the gateway would for that host — including any same-domain overlap peers and the catch-all. *)
  let repr_host (e : Endpoint.t Host_router.entry) =
    let pick = function
      | Host_pattern.Exact h :: _ -> h
      | Host_pattern.Suffix s :: _ -> "app" ^ s (* ".acme.com" -> "app.acme.com", matches "*.acme.com" *)
      | Host_pattern.Any :: _ -> "localhost"
      | [] -> "localhost"
    in
    pick e.Host_router.patterns
  in
  (* (port, resolver) bindings: prod = one routed port; dev = the routed GATEWAY (prod-identical,
     at the base) plus ONE forced port per endpoint at base+1+i — contiguous, in declaration order,
     so the ports read cleanly: the base routes by Host, base+1.. are the named endpoints, no gaps.
     A forced port resolves AS THE GATEWAY WOULD for that endpoint's own host (route_all of a
     representative host), so same-domain overlap peers and catch-all fall-through behave exactly like
     prod — no /etc/hosts and no Host header needed. Several same-domain endpoints each get a port,
     and each shows the same full stack. Another base (--port) moves the whole block, so that several
     instances never collide. *)
  let binds =
    if not dev then [ (Port_plan.gateway plan, by_host, allowed_for) ]
    else
      let forced =
        List.mapi
          (fun i (e : Endpoint.t Host_router.entry) ->
            let host = repr_host e in
            ( Port_plan.endpoint_port plan ~index:i,
              (fun ~host:(_ : string) -> handlers_for (Host_router.route_all router ~host)),
              fun ~host:(_ : string) ~path -> allowed_for ~host ~path ))
          entries
      in
      (Port_plan.gateway plan, by_host, allowed_for) :: forced
  in
  Eio.Switch.run @@ fun sw ->
  (* graceful shutdown ({!Drain}): SIGINT/SIGTERM stops accepting, lets the requests being answered
     finish (each bounded by [request_timeout]) for at most [grace] seconds, then closes what is left —
     idle keep-alive connections and websockets, whose clients reconnect to the next process. What a
     zero-downtime deploy / k8s rolling update needs, and what makes a dev restart take milliseconds.
     The signal reaches Eio through a self-pipe: the handler writes one byte (async-signal-safe) and a
     fiber blocked on the pipe begins the drain at once — no polling interval in the way. *)
  let drain = Drain.create () in
  let wake_r, wake_w = Unix.pipe ~cloexec:true () in
  let on_sig (_ : int) = try ignore (Unix.single_write_substring wake_w "!" 0 1) with Unix.Unix_error _ -> () in
  let prev_int = Sys.signal Sys.sigint (Sys.Signal_handle on_sig) in
  let prev_term = Sys.signal Sys.sigterm (Sys.Signal_handle on_sig) in
  let drained, resolve_drained = Eio.Promise.create () in
  Eio.Fiber.fork ~sw (fun () ->
      (* the handlers go back to what they were before the pipe closes, so a later signal can never
         write into an fd number reused by something else *)
      Fun.protect ~finally:(fun () -> Sys.set_signal Sys.sigint prev_int; Sys.set_signal Sys.sigterm prev_term; Unix.close wake_r; Unix.close wake_w) @@ fun () ->
      Eio.Fiber.first
        (fun () -> Eio_unix.await_readable wake_r; Drain.begin_stop drain)
        (fun () -> Eio.Promise.await (Drain.stopped drain));
      Drain.quiet drain ~clock ~grace;
      Eio.Promise.resolve resolve_drained ());
  (* the dev supervisor may hand us listening sockets it holds across restarts ([FENNEC_LISTEN_FDS]):
     connections made while the previous server stops and this one boots wait in the kernel's backlog
     instead of being refused — a reload lands on the new server the moment it accepts. Dev only. *)
  let inherited = if dev then Option.fold ~none:[] ~some:Dev_proto.parse_listen_fds (Sys.getenv_opt Dev_proto.env_listen_fds) else [] in
  let fd_of_int (n : int) : Unix.file_descr = Obj.magic n (* a Unix fd IS its int; the stdlib only hides the type *) in
  (* an inherited socket for a port this plan no longer binds (an endpoint was removed) is closed, so
     the supervisor can release it — a held port nobody accepts on would hang its clients *)
  List.iter (fun (port, fd) -> if not (List.exists (fun (p, _, _) -> p = port) binds) then (try Unix.close (fd_of_int fd) with Unix.Unix_error _ -> ())) inherited;
  let sockets port =
    match List.filter_map (fun (held, fd) -> if held = port then Some (fd_of_int fd) else None) inherited with
    | _ :: _ as held -> held
    | [] -> (
      match Listener.open_ where ~port with
      | Error why -> raise (Cannot_listen why)
      | Ok sockets ->
        (* dev, sockets of its own (the supervisor did not know the ports yet — the first boot):
           opt into SO_REUSEPORT AFTER the bind, so the supervisor can bind the same port BEFORE
           stopping this server and new connections queue for the next one (on BSD/macOS the
           last-bound listener takes them). Set after the bind, so a plain second bind — another
           server, a stale one — is still refused: conflict detection is untouched. *)
        if dev then List.iter (fun socket -> try Unix.setsockopt socket Unix.SO_REUSEPORT true with Unix.Unix_error _ -> ()) sockets;
        sockets)
  in
  let handle ?https ?allowed ~resolve flow addr =
    size_minor_heap ();   (* once per worker domain; then one domain-local read *)
    no_delay flow;
    handle_conn ~now ~clock ~timeout ~request_timeout ~fs ~on_error ?on_access ~drain ?https ?allowed ~resolve flow addr
  in
  let on_error e =
    (* a client going away mid-request (reset / broken pipe / EOF) is normal (a reload abandons
       in-flight connections) — not a server error; only genuinely unexpected errors get a line *)
    let s = Printexc.to_string e in
    let client_gone = e = End_of_file || contains s "Connection reset" || contains s "Connection_reset" || contains s "Broken pipe" || contains s "EPIPE" in
    if not client_gone then report "fennec: connection error: %s" s
  in
  let on_trouble e =
    if has_too_many_files e then
      report "fennec: %d files are open, and this process may not have more, so nobody can connect until some are closed. Each connection is one: raise the limit (ulimit -n, LimitNOFILE for systemd), or have fewer of them (max_conns)." (Open_files.limit ())
    else report "fennec: nobody can connect just now: %s" (Printexc.to_string e)
  in
  let door handle socket = (socket, ((Eio_unix.Net.import_socket_listening ~sw ~close_unix:true socket :> [ `Generic | `Unix ] Eio.Net.listening_socket_ty Eio.Resource.t), handle)) in
  let opened = List.concat_map (fun (port, resolve, allowed) -> List.map (door (handle ?https ~allowed ~resolve)) (sockets port)) binds in
  (* beside https the port of plain HTTP. What it is for can be done without, so a server that cannot have it goes on. *)
  let beside https =
    let its_port = Port_plan.gateway plan in
    match Https.plain_port https ~dev ~https:its_port with
    | Error why -> raise (Cannot_listen (`Bad_plan why))
    | Ok None -> []
    | Ok (Some port) -> (
      let answer = Https.answer_plain https ~plain:port ~https:its_port in
      let handle flow addr = handle ~resolve:(fun ~host:_ -> [ answer ]) flow addr in
      match Listener.open_ ~set_by:Dev_proto.env_http_port where ~port with
      | Ok sockets -> List.map (door handle) sockets
      | Error why ->
        let why = match why with `Port_in_use port -> Printf.sprintf "port %d is in use by another program" port | `Bad_plan why -> why in
        Https.tell (why ^ ". So nobody who comes with plain HTTP is sent here, and no authority can look there whether a name is yours");
        [])
  in
  let plain = Option.fold ~none:[] ~some:beside https in
  (* stop accepting when the drain begins; once it is quiet, cancel the rest (idle connections,
     websockets) instead of waiting for clients that will never hang up *)
  let accept () = Acceptor.run ~domain_mgr ~domains:parallelism ~clock ~places ~stop:(Drain.stopped drain) ~on_error ~on_trouble (List.map snd (opened @ plain)) in
  Eio.Fiber.fork ~sw (fun () -> Eio.Fiber.first accept (fun () -> Eio.Promise.await drained));
  (* only here: it does listen (a failed bind has left above) *)
  let told doors = List.concat_map (fun (socket, _) -> Listener.told socket) doors in
  on_listen { addresses = told opened; plain = told plain; urls = (if dev then named_urls ~tls:(https <> None) place entries else []) };
  (* an authority can look now *)
  Option.iter (Https.keep ~sw) https;
  Ok ()
  with Cannot_listen why -> Error (why :> [ `Bad_plan of string | `Port_in_use of int ]))

let%test "dev_urls: the ports run will bind, in declaration order, known before the bind" =
  let ep name hosts = Endpoint.make ~name ~hosts () in
  match Host_router.build [ ("web", [ "*" ], ep "web" [ "*" ]); ("app", [ "app.localhost" ], ep "app" [ "app.localhost" ]) ] with
  | Error _ -> false
  | Ok router ->
    let saved = Sys.getenv_opt Dev_proto.env_port in
    Unix.putenv Dev_proto.env_port "9183";
    let urls = dev_urls router in
    Unix.putenv Dev_proto.env_port (Option.value saved ~default:"");
    List.sort compare urls = [ ("app", "http://localhost:9185"); ("web", "http://localhost:9184") ]

(* ──── shutdown and restarts, end to end (the real [run], a real signal) ──── *)

(* a free loopback port: bind 0, read it back, release it *)
let free_port_ () =
  let s = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.setsockopt s Unix.SO_REUSEADDR true;
  Unix.bind s (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
  let p = match Unix.getsockname s with Unix.ADDR_INET (_, p) -> p | _ -> 0 in
  Unix.close s;
  p

let with_env_ vars f =
  let saved = List.map (fun (k, _) -> (k, Sys.getenv_opt k)) vars in
  List.iter (fun (k, v) -> Unix.putenv k v) vars;
  Fun.protect ~finally:(fun () -> List.iter (fun (k, v) -> Unix.putenv k (Option.value v ~default:"")) saved) f

(* the server of a test is for this machine only: a firewall may ask about each new program that listens to others *)
let at_ ?(host = "127.0.0.1") port = with_env_ [ (Dev_proto.env_port, string_of_int port); (Dev_proto.env_host, host) ]

let%test "shutdown: an idle keep-alive connection doesn't hold SIGTERM; a request being answered finishes with connection: close [budget 600ms: a 150 ms request drains]" =
  let port = free_port_ () in
  at_ port @@ fun () ->
  Eio_main.run @@ fun env ->
  let clock = Eio.Stdenv.clock env and net = Eio.Stdenv.net env in
  let ep =
    Endpoint.make ~name:"t" ~hosts:[ "*" ] ()
    |> Endpoint.get "/" (fun c -> Conn.text c "hi")
    |> Endpoint.get "/slow" (fun c -> Eio.Time.sleep clock 0.15; Conn.text c "late")
  in
  match Host_router.build [ ("t", [ "*" ], ep) ] with
  | Error _ -> false
  | Ok router ->
    let listening, ready = Eio.Promise.create () in
    let finished = ref None and slow = ref "" and idle_rest = ref None and signalled = ref infinity in
    Eio.Switch.run (fun sw ->
        Eio.Fiber.fork ~sw (fun () ->
            let r = run ~dev:false ~parallelism:1 ~on_listen:(fun _ -> Eio.Promise.resolve ready ()) ~env router in
            finished := Some (r, Eio.Time.now clock -. !signalled));
        Eio.Promise.await listening;
        let addr = `Tcp (Eio.Net.Ipaddr.V4.loopback, port) in
        (* an idle keep-alive connection: one answered request, then silence *)
        let idle = Eio.Net.connect ~sw net addr in
        Eio.Flow.copy_string "GET / HTTP/1.1\r\nHost: x\r\n\r\n" idle;
        let idle_r = Eio.Buf_read.of_flow idle ~max_size:65536 in
        ignore (Eio.Buf_read.line idle_r);
        (* a request still being answered when the signal lands *)
        Eio.Fiber.fork ~sw (fun () ->
            let c = Eio.Net.connect ~sw net addr in
            Eio.Flow.copy_string "GET /slow HTTP/1.1\r\nHost: x\r\n\r\n" c;
            slow := Eio.Buf_read.take_all (Eio.Buf_read.of_flow c ~max_size:65536));
        Eio.Time.sleep clock 0.03;
        signalled := Eio.Time.now clock;
        Unix.kill (Unix.getpid ()) Sys.sigterm;
        (* the server closes the idle connection: reading it ends instead of blocking *)
        idle_rest := Some (Eio.Time.with_timeout clock 2.0 (fun () -> Ok (Eio.Buf_read.take_all idle_r))));
    (* returned well inside the 10 s grace: the idle connection held nothing *)
    (match !finished with Some (Ok (), took) -> took < 1.0 | _ -> false)
    && (match !idle_rest with Some (Ok _) -> true | _ -> false)
    && contains !slow "late"
    && contains (String.lowercase_ascii !slow) "connection: close"

let%test "shutdown: a connection accepted before the signal whose request arrives just after is answered, not closed empty [budget 600ms: a 10 ms late request drains]" =
  let port = free_port_ () in
  at_ port @@ fun () ->
  Eio_main.run @@ fun env ->
  let clock = Eio.Stdenv.clock env and net = Eio.Stdenv.net env in
  let ep = Endpoint.make ~name:"t" ~hosts:[ "*" ] () |> Endpoint.get "/" (fun c -> Conn.text c "still answered") in
  match Host_router.build [ ("t", [ "*" ], ep) ] with
  | Error _ -> false
  | Ok router ->
    let answer = ref "" in
    Eio.Switch.run (fun sw ->
        let listening, ready = Eio.Promise.create () in
        Eio.Fiber.fork ~sw (fun () -> ignore (run ~dev:false ~parallelism:1 ~on_listen:(fun _ -> Eio.Promise.resolve ready ()) ~env router));
        Eio.Promise.await listening;
        (* connected (the server accepts it) — then the signal — then the request *)
        let c = Eio.Net.connect ~sw net (`Tcp (Eio.Net.Ipaddr.V4.loopback, port)) in
        Eio.Time.sleep clock 0.01;
        Unix.kill (Unix.getpid ()) Sys.sigterm;
        Eio.Time.sleep clock 0.01;
        Eio.Flow.copy_string "GET / HTTP/1.1\r\nHost: x\r\n\r\n" c;
        answer := Eio.Buf_read.take_all (Eio.Buf_read.of_flow c ~max_size:65536));
    contains !answer " 200 " && contains !answer "still answered"

let this_machine = Eio.Net.Ipaddr.V4.loopback

(* runs [test] beside a server for this endpoint, and ends it *)
let%fixture beside_server_ ?host ?timeout ?max_conns ?on_access endpoint test =
  let port = free_port_ () in
  at_ ?host port @@ fun () ->
  Eio_main.run @@ fun env ->
  let clock = Eio.Stdenv.clock env and listening, ready = Eio.Promise.create () in
  let router = Result.get_ok (Host_router.build [ ("t", [ "*" ], endpoint) ]) in
  let connect ~sw address = Eio.Net.connect ~sw (Eio.Stdenv.net env) (`Tcp (address, port)) in
  Eio.Switch.run @@ fun sw ->
  Eio.Fiber.fork ~sw (fun () -> ignore (run ?timeout ?max_conns ?on_access ~dev:false ~parallelism:1 ~on_listen:(fun _ -> Eio.Promise.resolve ready ()) ~env router));
  Eio.Promise.await listening;
  Fun.protect ~finally:(fun () -> Unix.kill (Unix.getpid ()) Sys.sigterm) (fun () -> test ~clock ~connect)

let%test_unit "who takes nothing, or does not come to an end, holds no place for long [budget 1s: each has its time]" =
  let path = Filename.temp_file "paw" ".bin" and large = String.make 10_000_000 'x' and log = ref [] in
  Out_channel.with_open_bin path (fun out -> output_string out large);
  Fun.protect ~finally:(fun () -> Sys.remove path) @@ fun () ->
  let endpoint =
    Endpoint.make ~name:"t" ~hosts:[ "*" ] ()
    |> Endpoint.get "/" (fun c -> Conn.text c "still answered")
    |> Endpoint.get "/large" (fun c -> Conn.text c large)
    |> Endpoint.get "/file" (fun c -> Conn.send_file c ~path ())
    |> Endpoint.get "/stream" (fun c -> Conn.send_chunked c ~content_type:"text/plain" (fun emit -> while true do emit large done))
  in
  let get path = "GET " ^ path ^ " HTTP/1.1\r\nHost: x\r\n\r\n" in
  let test ~clock ~connect =
    (* there is one place, and somebody waits for it *)
    let then_another (what, words) =
      Eio.Switch.run @@ fun sw ->
      let say words = let c = connect ~sw this_machine in Eio.Flow.copy_string words c; c in
      ignore (say words);
      let first_line () = Eio.Buf_read.line (Eio.Buf_read.of_flow (say (get "/")) ~max_size:65536) in
      match Eio.Time.with_timeout_exn clock 2. first_line with
      | line -> Hunt_unit.check what (contains line " 200 ")
      | exception Eio.Time.Timeout -> Hunt_unit.check (what ^ " holds its place") false
    in
    List.iter then_another
      [ ("nothing taken of a page", get "/large"); ("nothing of a file", get "/file"); ("nothing of a stream", get "/stream"); ("nothing said", "");
        ("half a head", "GET / HTTP/1.1\r\nHo"); ("half a body", "POST / HTTP/1.1\r\nHost: x\r\nContent-Length: 9\r\n\r\nhalf") ]
  in
  beside_server_ ~timeout:0.05 ~max_conns:1 ~on_access:(fun a -> log := (a.path, a.status) :: !log) endpoint test;
  Hunt_unit.check "what the log has of them" (List.filter (fun (path, _) -> path <> "/") (List.rev !log) = [ ("/large", 200); ("/file", 200); ("/stream", 200); ("", 408); ("", 408) ])

let%test_unit "in production every address of the machine is served, and with FENNEC_HOST that one alone [budget 500ms: two servers]" =
  (* the address that this machine would send from; nothing is sent *)
  let own =
    let socket = Unix.socket ~cloexec:true Unix.PF_INET Unix.SOCK_DGRAM 0 in
    Fun.protect ~finally:(fun () -> Unix.close socket) @@ fun () ->
    match Unix.connect socket (ADDR_INET (Unix.inet_addr_of_string "192.0.2.1", 9)); Unix.getsockname socket with
    | ADDR_INET (address, _) -> Eio_unix.Net.Ipaddr.of_unix address
    | ADDR_UNIX _ | (exception Unix.Unix_error _) -> Hunt_unit.skip "this machine has no address in a network"
  in
  let who = Endpoint.make ~name:"t" ~hosts:[ "*" ] () |> Endpoint.get "/" (fun c -> Conn.text c ("you are " ^ Option.value (Conn.remote_ip c) ~default:"nobody")) in
  let answers ~connect address =
    Eio.Switch.run @@ fun sw ->
    match connect ~sw address with
    | c -> Eio.Flow.copy_string "GET / HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n" c; contains (Eio.Buf_read.take_all (Eio.Buf_read.of_flow c ~max_size:65536)) ("you are " ^ Ip.to_string address)
    | exception Eio.Io (Eio.Net.E (Connection_failure _), _) -> false
  in
  let served ?host () = beside_server_ ?host who (fun ~clock:_ ~connect -> List.map (answers ~connect) [ own; this_machine; Eio.Net.Ipaddr.V6.loopback ]) in
  Hunt_unit.check "all, each client with its address as it writes it" (served ~host:"" () = [ true; true; true ]);
  Hunt_unit.check "one" (served ~host:"127.0.0.1" () = [ false; true; false ])

let%test_unit "websockets that break off without a word give their places back, and a failure of the app in one is in the log" =
  let log = ref [] and closed = ref 0 in
  let join (ch : Ws_channel.t) = ch.on_text <- failwith; ch.on_close <- (fun () -> incr closed) in
  let endpoint = Endpoint.make ~name:"t" ~hosts:[ "*" ] () |> Endpoint.use (Websocket.make "/ws" join) |> Endpoint.get "/" (fun c -> Conn.text c "still answered") in
  let test ~clock ~connect =
    let ask ?(say = ignore) head =
      Eio.Switch.run @@ fun sw ->
      let c = connect ~sw this_machine in
      Eio.Flow.copy_string (head ^ "\r\nHost: x\r\n\r\n") c;
      let first = Eio.Buf_read.line (Eio.Buf_read.of_flow c ~max_size:65536) in
      say c; first
    in
    let upgrade = "GET /ws HTTP/1.1\r\nUpgrade: websocket\r\nConnection: Upgrade\r\nSec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ==" in
    for _ = 1 to 5 do ignore (ask upgrade) done;
    ignore (ask upgrade ~say:(fun c -> Eio.Buf_write.with_flow c (fun w -> Ws.write_masked_frame w { Ws.fin = true; rsv1 = false; opcode = Ws.Text; payload = "no such room" })));
    Hunt_unit.check "still answered" (contains (ask "GET / HTTP/1.1") " 200 ");
    while !log = [] || !closed < 6 do Eio.Time.sleep clock 0.001 done
  in
  beside_server_ ~max_conns:2 ~on_access:(fun a -> log := a :: !log) endpoint test;
  Hunt_unit.check "each is closed once" (!closed = 6);
  Hunt_unit.check "the failure is told"
    (List.exists (fun (a : Access.t) -> a.meth = "WS" && a.path = "/ws" && a.status = 500 && match a.error with Some e -> contains e "no such room" | None -> false) !log)

let%test "dev: a connection made while no server runs waits in the inherited socket and is answered by the next server" =
  let port = free_port_ () in
  let held = Unix.socket ~cloexec:true Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.setsockopt held Unix.SO_REUSEADDR true;
  Unix.bind held (Unix.ADDR_INET (Unix.inet_addr_loopback, port));
  Unix.listen held 16;
  (* the client connects BEFORE any server exists: the kernel queues it on the held socket *)
  let client = Unix.socket ~cloexec:true Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.connect client (Unix.ADDR_INET (Unix.inet_addr_loopback, port));
  let request = "GET / HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n" in
  ignore (Unix.write_substring client request 0 (String.length request));
  let fd_int : int = Obj.magic held in
  with_env_ [ (Dev_proto.env_port, string_of_int port); (Dev_proto.env_listen_fds, Dev_proto.encode_listen_fds [ (port, fd_int) ]) ] @@ fun () ->
  Eio_main.run @@ fun env ->
  let ep = Endpoint.make ~name:"t" ~hosts:[ "*" ] () |> Endpoint.get "/" (fun c -> Conn.text c "queued and answered") in
  match Host_router.build [ ("t", [ "*" ], ep) ] with
  | Error _ -> false
  | Ok router ->
    let answer = ref "" in
    Eio.Switch.run (fun sw ->
        let listening, ready = Eio.Promise.create () in
        Eio.Fiber.fork ~sw (fun () -> ignore (run ~dev:true ~parallelism:1 ~on_listen:(fun _ -> Eio.Promise.resolve ready ()) ~env router));
        Eio.Promise.await listening;
        let flow = Eio_unix.Net.import_socket_stream ~sw ~close_unix:true client in
        answer := Eio.Buf_read.take_all (Eio.Buf_read.of_flow flow ~max_size:65536);
        Unix.kill (Unix.getpid ()) Sys.sigterm);
    contains !answer " 200 " && contains !answer "queued and answered"
