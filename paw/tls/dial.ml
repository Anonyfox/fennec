(* A connection to another server. What counts is that it goes on, and not how long all of it takes: a large answer over a bad line
   may need an hour. But one that says nothing, or takes nothing, would hold whoever calls it for as long as it likes. *)

type flow = [ Eio.Flow.two_way_ty | Eio.Resource.close_ty ] Eio.Resource.t

let say name fmt = Printf.ksprintf (fun why -> failwith (name ^ " " ^ why)) fmt
let place text ~usual =
  let host, port =
    match String.rindex_opt text ':' with
    | Some i when not (String.contains_from text i ']') -> (String.sub text 0 i, String.sub text (i + 1) (String.length text - i - 1))
    | _ -> (text, "")
  in
  let host =
    if String.starts_with ~prefix:"[" host && String.ends_with ~suffix:"]" host then String.sub host 1 (String.length host - 2)
    else if String.contains host ':' then say (Printf.sprintf "%S" text) "is no host: an address of IPv6 stands in brackets, as in [::1]:80"
    else host
  in
  if host = "" || String.exists (fun c -> c <= ' ' || c > '~') host then say (Printf.sprintf "%S" host) "is no host that can be called (one with other letters is written as xn--…)";
  match int_of_string_opt port with
  | Some n when n > 0 && n < 65536 -> (host, n)
  | None when port = "" -> (host, usual)
  | _ -> say (Printf.sprintf "%S" port) "is no port"

let because = function
  | Eio.Io (Eio.Net.E (Connection_failure (Refused _)), _) -> "nobody listens there"
  | Eio.Io (Eio.Exn.X (Eio_unix.Unix_error (code, _, _)), _) -> Unix.error_message code
  | e -> Printexc.to_string e

module Watched = struct
  type t = {
    socket : flow;
    name : string;
    patience : float;
    sleep : float -> unit;
    mutable steps : int;
    mutable writes : bool;
    mutable lost : exn option; (* what the connection ended with *)
    mutable look : Cstruct.t -> unit; (* at what comes next *)
  }

  (* While something is sent, nothing has to come, and the other way round: so a step of either is one of both. *)
  let in_time t go_on =
    let rec look () =
      let before = t.steps in
      t.sleep t.patience;
      if t.steps = before then say t.name "has %s nothing for %g s" (if t.writes then "taken" else "sent") t.patience;
      look ()
    in
    match Eio.Fiber.first go_on look with
    | result -> t.steps <- t.steps + 1; result
    | exception ((End_of_file | Eio.Io _) as e) -> t.lost <- Some e; raise e

  let read_methods = []

  let single_read t into =
    let many = in_time t (fun () -> Eio.Flow.single_read t.socket into) in
    let look = t.look in
    t.look <- ignore;
    look (Cstruct.sub into 0 many);
    many

  let single_write t what =
    t.writes <- true;
    Fun.protect ~finally:(fun () -> t.writes <- false) (fun () -> in_time t (fun () -> Eio.Flow.single_write t.socket what))

  let copy t ~src = Eio.Flow.Pi.simple_copy ~single_write t ~src
  let shutdown t what = Eio.Flow.shutdown t.socket what
end

let watched : (Watched.t, [ Eio.Flow.two_way_ty | Eio.Resource.close_ty ]) Eio.Resource.handler =
  Eio.Resource.handler (H (Eio.Resource.Close, fun (t : Watched.t) -> Eio.Resource.close t.socket) :: Eio.Resource.bindings (Eio.Flow.Pi.two_way (module Watched)))

type t = { host : string; name : string; address : string; connection : Watched.t; flow : flow }

let flow t = t.flow
let address t = t.address
let fail t fmt = say t.name fmt

(* A name often has an address to which there is no way from here, one of IPv6 above all, or one whose server is down. So the next one
   is tried beside it when it has not answered for a moment, as RFC 8305 wants it. *)
let rec first_of ~sleep ~sw net = function
  | [] -> invalid_arg "Dial.first_of"
  | [ address ] -> (address, Eio.Net.connect ~sw net address)
  | address :: others ->
    let failed, fail = Eio.Promise.create () in
    Eio.Fiber.first
      (fun () -> try (address, Eio.Net.connect ~sw net address) with Eio.Io _ -> Eio.Promise.resolve fail (); Eio.Fiber.await_cancel ())
      (fun () ->
        Eio.Fiber.first (fun () -> sleep 0.25) (fun () -> Eio.Promise.await failed);
        try first_of ~sleep ~sw net others with Eio.Io _ as e -> Eio.Promise.await failed; raise e)

let open_ ~sleep ~net ~patience ?(public = false) ~host ~port use =
  let name = Printf.sprintf (if String.contains host ':' then "[%s]:%d" else "%s:%d") host port in
  Eio.Switch.run @@ fun sw ->
  let address, socket =
    match Eio.Net.getaddrinfo_stream ~service:(string_of_int port) net host with
    | [] | (exception Eio.Io _) -> say host "has no address: there is no server of this name, or nobody here who can be asked for it"
    | addresses -> (
      let may_be_called = function `Tcp (address, _) -> (not public) || Ip.is_public address | `Unix _ -> not public in
      let addresses = List.filter may_be_called addresses in
      if addresses = [] then say host "is in a private network, and only the internet is called here";
      match Eio.Fiber.first (fun () -> Some (first_of ~sleep ~sw net addresses)) (fun () -> sleep (Float.min patience 30.); None) with
      | Some (`Tcp (address, _), socket) -> (Ip.to_string (Ip.plain address), (socket :> flow))
      | Some (`Unix path, socket) -> (path, (socket :> flow))
      | None -> say name "does not answer"
      | exception (Eio.Io _ as e) -> say name "cannot be reached: %s" (because e))
  in
  let connection = { Watched.socket; name; patience; sleep; steps = 0; writes = false; lost = None; look = ignore } in
  match use { host; name; address; connection; flow = Eio.Resource.T (connection, watched) } with
  | result -> result
  | exception (End_of_file | Eio.Io (Eio.Net.E (Connection_reset _), _)) when connection.lost <> None -> say name "has ended the connection"
  | exception (Eio.Io _ as e) when connection.lost <> None -> say name "cannot be reached any more: %s" (because e)
  | exception Tls_eio.Tls_failure (`Error (`AuthenticationFailure why)) ->
    say name "has a certificate that is not accepted: %s" (Format.asprintf "%a" X509.Validation.pp_validation_error why)
  | exception Tls_eio.Tls_failure why -> say name "speaks no TLS that is understood here: %s" (Tls.Engine.string_of_failure why)
  | exception Tls_eio.Tls_alert why -> say name "does not go on with TLS: %s" (Tls.Packet.alert_type_to_string why)

let connect ~net ?(patience = 30.) ?public ~host ~port use = open_ ~sleep:Eio_unix.sleep ~net ~patience ?public ~host ~port use

(* Read once: that takes 30 ms, and another program on macOS. *)
let trusted =
  let known = Atomic.make None in
  fun () ->
    match Atomic.get known with
    | Some known -> known
    | None -> (
      match Ca_certs.authenticator () with
      | Ok one -> Atomic.set known (Some one); one
      | Error (`Msg why) -> failwith ("this machine has no list of the authorities to trust (on Linux it is the package ca-certificates): " ^ why))

let secure ?authenticator t =
  Mirage_crypto_rng_unix.use_default ();
  let authenticator = match authenticator with Some one -> one | None -> trusted () in
  (* TLS would wait for more of it *)
  let handshake = '\x16' and alert = '\x15' in
  t.connection.look <-
    (fun first ->
      let begins = Cstruct.get_char first 0 in
      if begins <> handshake && begins <> alert then fail t "speaks no TLS here: it begins with %S" (Cstruct.to_string first ~len:(min 40 (Cstruct.length first))));
  let config ?ip () = match Tls.Config.client ~ciphers:Tls_ciphers.ours ~authenticator ?ip () with Ok config -> config | Error (`Msg why) -> failwith ("TLS: " ^ why) in
  let begun =
    match (Ipaddr.of_string t.host, Result.bind (Domain_name.of_string t.host) Domain_name.host) with
    | Ok ip, _ -> Tls_eio.client_of_flow (config ~ip ()) t.flow
    | _, Ok host -> Tls_eio.client_of_flow (config ()) ~host t.flow
    | _, Error (`Msg why) -> fail t "has no name that a certificate could be for: %s" why
  in
  { t with flow = (begun :> flow) }

(* ──── tests ──── *)

let%fixture told_ f = match f () with () -> "all is well" | exception Failure why -> why

(* [dial ~addresses use]: as {!connect}, but time goes by itself, and each connection is what [addresses] says *)
let%fixture beside_ test =
  Fast_clock.run @@ fun ~timeout:_ ~sleep ~now ->
  let net = Eio_mock.Net.make "net" in
  test ~sleep ~now (fun addresses use ->
      Eio_mock.Net.on_getaddrinfo net [ `Return (List.map (fun _ -> `Tcp (Eio.Net.Ipaddr.V4.loopback, 80)) addresses) ];
      Eio_mock.Net.on_connect net addresses;
      open_ ~sleep ~net ~patience:30. ~host:"shop.test" ~port:80 use)

let%test_unit "one that says nothing is given up, and not one that takes hours" =
  beside_ @@ fun ~sleep ~now dial ->
  let server = Eio_mock.Flow.make "server" and heard = ref 0 in
  let after seconds what = `Run (fun () -> sleep seconds; what) in
  Eio_mock.Flow.on_read server (List.init 360 (fun _ -> after 20. "a") @ [ after 40. "b" ]);
  let listen t = while true do heard := !heard + Eio.Flow.single_read (flow t) (Cstruct.create 10) done in
  Hunt_unit.check_eq "silent" ~expected:"shop.test:80 has sent nothing for 30 s" ~got:(told_ (fun () -> dial [ `Return server ] listen));
  Hunt_unit.check "after two hours, in which a letter came now and then" (!heard = 360 && now () = 7230.);
  Eio_mock.Flow.on_copy_bytes server (List.init 100 (fun _ -> after 20. 5) @ [ after 40. 5 ]);
  Eio_mock.Flow.on_read server [ after 2000. "taken"; `Run Eio.Fiber.await_cancel ];
  let send t = Eio.Flow.copy_string (String.make 600 'x') (flow t) in
  let answer t = Eio.Fiber.first (fun () -> send t; Eio.Fiber.await_cancel ()) (fun () -> listen t) in
  Hunt_unit.check_eq "deaf" ~expected:"shop.test:80 has taken nothing for 30 s" ~got:(told_ (fun () -> dial [ `Return server ] answer));
  Hunt_unit.check "what is sent goes on, also while an answer is awaited" (!heard = 365);
  Eio_mock.Flow.on_read server [ `Return "half of it" ];
  Hunt_unit.check_eq "ended" ~expected:"shop.test:80 has ended the connection" ~got:(told_ (fun () -> dial [ `Return server ] listen))

let%test_unit "of several addresses it is the first that answers" =
  beside_ @@ fun ~sleep:_ ~now dial ->
  let server = Eio_mock.Flow.make "server" and silent = `Run Eio.Fiber.await_cancel in
  let because code = Eio_unix.Unix_error (code, "connect", "") in
  let refused = `Raise (Eio.Net.err (Connection_failure (Refused (because ECONNREFUSED)))) in
  let far = `Raise (Eio.Exn.create (Eio.Exn.X (because EHOSTUNREACH))) in
  let took what seconds addresses outcome =
    let began = now () in
    Hunt_unit.check_eq what ~expected:outcome ~got:(told_ (fun () -> dial addresses ignore));
    Hunt_unit.check_eq (what ^ ", the time") ~show:string_of_float ~expected:seconds ~got:(now () -. began)
  in
  took "one that hangs is left behind" 0.25 [ silent; `Return server ] "all is well";
  took "one that is not there at once" 0. [ far; refused; `Return server ] "all is well";
  took "none is there" 0. [ far; refused ] "shop.test:80 cannot be reached: nobody listens there";
  took "none answers" 30. [ silent; silent ] "shop.test:80 does not answer";
  took "no address" 0. [] "shop.test has no address: there is no server of this name, or nobody here who can be asked for it"

let%test_unit "where a user says, only the internet is called" =
  let ours = `Tcp (Eio.Net.Ipaddr.V4.loopback, 80) and theirs = `Tcp (Eio.Net.Ipaddr.of_raw "\008\008\008\008", 80) in
  Fast_clock.run @@ fun ~timeout:_ ~sleep ~now:_ ->
  let net = Eio_mock.Net.make "net" in
  let call addresses =
    Eio_mock.Net.on_getaddrinfo net [ `Return addresses ];
    Eio_mock.Net.on_connect net [ `Return (Eio_mock.Flow.make "server") ];
    match open_ ~sleep ~net ~patience:30. ~public:true ~host:"hook.test" ~port:80 address with address -> address | exception Failure why -> why
  in
  Hunt_unit.check_eq "a name that leads to this machine" ~expected:"hook.test is in a private network, and only the internet is called here" ~got:(call [ ours ]);
  Hunt_unit.check_eq "one that leads to both" ~expected:"8.8.8.8" ~got:(call [ ours; theirs ])

let%test_unit "TLS is for the server that was meant [budget 500ms: shakes hands]" =
  let certificate = Tls_termination.self_signed ~hosts:[ "localhost" ] () in
  let own = match (Tls.Config.of_server certificate).own_certificates with `Single (one :: _, _) -> one | _ -> assert false in
  let authenticator = X509.Authenticator.cert_fingerprint ~time:(fun () -> None) ~hash:`SHA256 ~fingerprint:(X509.Certificate.fingerprint `SHA256 own) in
  Test_server.run (fun flow ->
      let flow = Tls_eio.server_of_flow certificate flow in
      Eio.Flow.copy_string (Eio.Buf_read.line (Eio.Buf_read.of_flow ~max_size:100 flow) ^ ", too\n") flow)
  @@ fun ~net ~port ->
  let greet ?authenticator host =
    told_ @@ fun () ->
    connect ~net ~host ~port @@ fun server ->
    let server = secure ?authenticator server in
    Eio.Flow.copy_string "hello\n" (flow server);
    failwith (Eio.Buf_read.line (Eio.Buf_read.of_flow ~max_size:100 (flow server)))
  in
  Hunt_unit.check_eq "for it" ~expected:"hello, too" ~got:(greet ~authenticator "localhost");
  let refused what got = Hunt_unit.check what (Hunt_unit.contains got "has a certificate that is not accepted: ") in
  refused "of nobody that this machine trusts" (greet "localhost");
  refused "for another name" (greet ~authenticator "127.0.0.1")

let%test_unit "one that speaks no TLS [budget 200ms: a real connection]" =
  Test_server.run (fun flow -> Eio.Flow.copy_string "220 mail.example.com ESMTP\r\n" flow; Eio.Fiber.await_cancel ()) @@ fun ~net ~port ->
  let got = told_ (fun () -> connect ~net ~host:"127.0.0.1" ~port (fun server -> ignore (secure server))) in
  Hunt_unit.check_eq "said" ~expected:(Printf.sprintf {|127.0.0.1:%d speaks no TLS here: it begins with "220 mail.example.com ESMTP\r\n"|} port) ~got
