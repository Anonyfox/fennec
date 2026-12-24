(* A minimal outbound HTTP(S) client — born for the ACME flow, and the server-side client for any
   outbound call a service makes (webhook deliveries, internal hops). The hunt client is test-only
   (the prod-lean guard forbids it in a server binary), so this is the small prod-safe client over
   the same tls-eio + x509 + ca-certs the server already links. [https://] verifies the peer against
   the OS trust store (never downgraded); [http://] is the plain-TCP form for loopback/internal
   consumers. One request per connection (Connection: close → read the body to EOF), which is plenty
   for ACME's handful of calls and for one-delivery-per-intent webhook workers.

   Pure-OCaml TLS/crypto stack (no new native deps beyond what TLS termination already pulled). *)

type response = { status : int; headers : (string * string) list; body : string }

(* parse http(s)://host[:port]/path → (tls, host, port, path) *)
let parse_url url =
  let tls, rest =
    if String.length url > 8 && String.sub url 0 8 = "https://" then (true, String.sub url 8 (String.length url - 8))
    else if String.length url > 7 && String.sub url 0 7 = "http://" then (false, String.sub url 7 (String.length url - 7))
    else failwith ("https_client: not an http(s) URL: " ^ url)
  in
  let host_port, path = match String.index_opt rest '/' with Some i -> (String.sub rest 0 i, String.sub rest i (String.length rest - i)) | None -> (rest, "/") in
  let host, port = match String.index_opt host_port ':' with Some i -> (String.sub host_port 0 i, int_of_string (String.sub host_port (i + 1) (String.length host_port - i - 1))) | None -> (host_port, if tls then 443 else 80) in
  (tls, host, port, if path = "" then "/" else path)

let header_get headers k =
  let k = String.lowercase_ascii k in
  List.find_map (fun (h, v) -> if String.lowercase_ascii h = k then Some v else None) headers

(* the default authenticator verifies the peer against the OS trust store (ca-certs); a test/pebble
   caller passes its own (e.g. trusting pebble's CA, or X509.Authenticator.null) *)
let default_authenticator () =
  match Ca_certs.authenticator () with Ok a -> a | Error (`Msg m) -> failwith ("https_client: no system trust store — " ^ m)

(* the first of its addresses that answers: a name often has one of IPv6 too, which this machine may have no way to *)
let rec connect ~sw net host = function
  | [] -> failwith ("cannot resolve " ^ host)
  | [ address ] -> Eio.Net.connect ~sw net address
  | address :: others -> ( try Eio.Net.connect ~sw net address with Eio.Io (Eio.Net.E (Connection_failure _), _) -> connect ~sw net host others)

let request ~net ?authenticator ~meth ?(headers = []) ?(body = "") url : response =
  let tls, host, port, path = parse_url url in
  (* the Host header must carry the non-default port, or the server (e.g. ACME) builds back-reference
     URLs without it *)
  let host_header = if (tls && port = 443) || ((not tls) && port = 80) then host else Printf.sprintf "%s:%d" host port in
  Eio.Switch.run @@ fun sw ->
  let raw = connect ~sw net host (Eio.Net.getaddrinfo_stream ~service:(string_of_int port) net host) in
  (* one conversation, whatever the flow (a TLS session or the raw socket) *)
  let converse flow =
    let req =
      (* a User-Agent is mandatory at Let's Encrypt (and pebble); Connection: close keeps it one-shot *)
      Printf.sprintf "%s %s HTTP/1.1\r\nHost: %s\r\nUser-Agent: fennec-paw\r\nConnection: close\r\nContent-Length: %d\r\n%s\r\n%s" meth path host_header
        (String.length body)
        (String.concat "" (List.map (fun (k, v) -> k ^ ": " ^ v ^ "\r\n") headers))
        body
    in
    Eio.Flow.copy_string req flow;
    let r = Eio.Buf_read.of_flow flow ~max_size:(8 * 1024 * 1024) in
    let status = match String.split_on_char ' ' (Eio.Buf_read.line r) with _ :: code :: _ -> int_of_string code | _ -> 0 in
    let rec hdrs acc =
      match Eio.Buf_read.line r with
      | "" -> List.rev acc
      | line -> ( match String.index_opt line ':' with Some i -> hdrs ((String.trim (String.sub line 0 i), String.trim (String.sub line (i + 1) (String.length line - i - 1))) :: acc) | None -> hdrs acc)
      | exception End_of_file -> List.rev acc
    in
    let headers = hdrs [] in
    (* read the body by Content-Length (the server may keep the connection alive despite our
       [Connection: close], so reading to EOF would hang); HEAD has no body; absent Content-Length,
       fall back to read-to-EOF *)
    let body =
      if meth = "HEAD" then ""
      else
        match Option.bind (header_get headers "content-length") (fun s -> int_of_string_opt (String.trim s)) with
        | Some len -> ( try Eio.Buf_read.take len r with _ -> "")
        | None -> Eio.Buf_read.take_all r
    in
    { status; headers; body }
  in
  if not tls then converse raw
  else begin
    Mirage_crypto_rng_unix.use_default ();
    let authenticator = match authenticator with Some a -> a | None -> default_authenticator () in
    let cfg = Tls.Config.client ~authenticator () |> function Ok c -> c | Error (`Msg m) -> failwith ("https_client: TLS config — " ^ m) in
    let host_dn =
      match Domain_name.of_string host with
      | Ok d -> ( match Domain_name.host d with Ok h -> h | Error (`Msg m) -> failwith ("https_client: bad host — " ^ m))
      | Error (`Msg m) -> failwith ("https_client: bad host — " ^ m)
    in
    converse (Tls_eio.client_of_flow cfg ~host:host_dn raw)
  end
