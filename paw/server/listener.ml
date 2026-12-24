(* Where a server listens, and the sockets it does that with. *)

type t = Everywhere | At of Unix.inet_addr list

(* the addresses of a name, such as localhost: that is often one of IPv4 and one of IPv6 *)
let named name =
  let address (found : Unix.addr_info) = match found.ai_addr with Unix.ADDR_INET (address, _) -> Some address | ADDR_UNIX _ -> None in
  Unix.getaddrinfo name "" [ Unix.AI_SOCKTYPE Unix.SOCK_STREAM ] |> List.filter_map address |> List.sort_uniq compare

let read ~dev = function
  | "" -> Ok (if dev then At [ Unix.inet_addr_loopback ] else Everywhere)
  | host -> (
    match Unix.inet_addr_of_string host with
    | address -> Ok (if address = Unix.inet6_addr_any then Everywhere else At [ address ])
    | exception Failure _ -> (
      match named host with
      | _ :: _ as addresses -> Ok (At addresses)
      | [] -> Error (Printf.sprintf "%s is %S. That has to be an address of this machine, such as 127.0.0.1 or ::1, or a name of one" Dev_proto.env_host host)))

let set name = Option.value (Sys.getenv_opt name) ~default:""
let of_env ~dev = read ~dev (set Dev_proto.env_host)

let port_of name =
  match (set name, int_of_string_opt (set name)) with
  | "", _ -> None
  | _, Some port when 0 < port && port < 1 lsl 16 -> Some (Ok port)
  | text, _ -> Some (Error (Printf.sprintf "%s is %S, and a port is a number from 1 to 65535" name text))

let port ~dev ~tls =
  let usual = Ok (if dev then 4000 else if tls then 443 else 80) in
  match (port_of Dev_proto.env_port, if dev then None else port_of "PORT") with Some port, _ | None, Some port -> port | None, None -> usual

let plain_port () = Option.value (port_of Dev_proto.env_http_port) ~default:(Ok 80)

(* ──── the sockets ──── *)

(* So many can wait until they are accepted: all come back at once when a server has begun anew. The system may allow less. *)
let waiting = 1024

(* [beside]: also where another process listens that allows it *)
let bound ~for_both ~beside address port =
  let place = Unix.ADDR_INET (address, port) in
  let socket = Unix.socket ~cloexec:true (Unix.domain_of_sockaddr place) Unix.SOCK_STREAM 0 in
  try
    Unix.setsockopt socket Unix.SO_REUSEADDR true;
    if beside then Unix.setsockopt socket Unix.SO_REUSEPORT true;
    if Unix.is_inet6_addr address then Unix.setsockopt socket Unix.IPV6_ONLY (not for_both);
    Unix.bind socket place;
    socket
  with e -> Unix.close socket; raise e

(* macOS lets a socket for all addresses stand beside those that another program has for some of them. Whoever comes to one of these
   gets the other program, and nobody is told. *)
let make_sure_that_it_is_free port =
  let try_ address =
    match bound ~for_both:false ~beside:false address port with
    | socket -> Unix.close socket
    | exception Unix.Unix_error (e, _, _) when e <> EADDRINUSE -> ()
  in
  List.iter try_ [ Unix.inet_addr_any; Unix.inet_addr_loopback; Unix.inet6_addr_loopback ]

(* one socket for IPv6 and IPv4, or where the system knows no IPv6 one for IPv4 *)
let everywhere ?(bound = bound) ~beside port =
  if not beside then make_sure_that_it_is_free port;
  try bound ~for_both:true ~beside Unix.inet6_addr_any port
  with Unix.Unix_error (e, _, _) when e <> EADDRINUSE && e <> EACCES -> bound ~for_both:false ~beside Unix.inet_addr_any port

let shut sockets = List.iter Unix.close sockets

(* of a name's addresses those that can be had: /etc/hosts may give localhost one of IPv6 where the system has none *)
let at ~beside addresses port =
  let add (sockets, why) address =
    match bound ~for_both:false ~beside address port with
    | socket -> (socket :: sockets, why)
    | exception (Unix.Unix_error (EADDRINUSE, _, _) as taken) -> shut sockets; raise taken
    | exception (Unix.Unix_error _ as why) -> (sockets, Some why)
  in
  match List.fold_left add ([], None) addresses with [], Some why -> raise why | sockets, _ -> List.rev sockets

let listening sockets = try List.iter (fun socket -> Unix.listen socket waiting) sockets; sockets with e -> shut sockets; raise e

let open_ ?(beside = false) ?(set_by = Dev_proto.env_port) t ~port =
  match listening (match t with Everywhere -> [ everywhere ~beside port ] | At addresses -> at ~beside addresses port) with
  | sockets -> Ok sockets
  | exception Unix.Unix_error (EADDRINUSE, _, _) -> Error (`Port_in_use port)
  | exception Unix.Unix_error (EACCES, _, _) ->
    Error (`Bad_plan (Printf.sprintf "port %d needs more rights than this user has (on Linux those of root, or cap_net_bind_service). %s=8080 sets another one" port set_by))
  | exception Unix.Unix_error ((EADDRNOTAVAIL | EAFNOSUPPORT), _, _) ->
    Error (`Bad_plan (Printf.sprintf "%s is %S, and that is no address of this machine" Dev_proto.env_host (set Dev_proto.env_host)))

(* ──── what is told of them ──── *)

let in_url address = if Unix.is_inet6_addr address then "[" ^ Unix.string_of_inet_addr address ^ "]" else Unix.string_of_inet_addr address

let told socket =
  let at address port = Printf.sprintf "%s:%d" (in_url address) port in
  match Unix.getsockname socket with
  | Unix.ADDR_INET (address, port) when address = Unix.inet6_addr_any -> [ at Unix.inet_addr_any port; at address port ]
  | ADDR_INET (address, port) -> [ at address port ]
  | ADDR_UNIX path -> [ path ]

let host = function
  | At (first :: _ as addresses) when not (List.exists (fun a -> a = Unix.inet_addr_any || a = Unix.inet_addr_loopback) addresses) -> in_url first
  | Everywhere | At _ -> "localhost"

(* ──── tests ──── *)

let six = Unix.inet_addr_of_string

let%test "by itself a server in production listens at every address, and one in development only for this machine" =
  read ~dev:false "" = Ok Everywhere && read ~dev:true "" = Ok (At [ Unix.inet_addr_loopback ])

let%test "FENNEC_HOST is an address, or a name of some" =
  read ~dev:true "::" = Ok Everywhere
  && read ~dev:true "0::0" = Ok Everywhere
  && read ~dev:true "0.0.0.0" = Ok (At [ Unix.inet_addr_any ])
  && read ~dev:false "fd00::7" = Ok (At [ six "fd00::7" ])
  && match read ~dev:false "localhost" with Ok (At addresses) -> List.mem Unix.inet_addr_loopback addresses | _ -> false

let%test "what is neither is told, and not taken for everywhere" =
  read ~dev:false "10.0.0.0/8" = Error {|FENNEC_HOST is "10.0.0.0/8". That has to be an address of this machine, such as 127.0.0.1 or ::1, or a name of one|}

let%fixture with_ vars test =
  let before = List.map (fun (name, _) -> (name, set name)) vars in
  List.iter (fun (name, value) -> Unix.putenv name value) vars;
  Fun.protect ~finally:(fun () -> List.iter (fun (name, value) -> Unix.putenv name value) before) test

let%test "the port: FENNEC_PORT, in production else PORT, else the usual one" =
  with_ [ ("FENNEC_PORT", ""); ("PORT", "") ] (fun () -> port ~dev:true ~tls:false = Ok 4000 && port ~dev:false ~tls:false = Ok 80 && port ~dev:false ~tls:true = Ok 443)
  && with_ [ ("FENNEC_PORT", ""); ("PORT", "5000") ] (fun () -> port ~dev:true ~tls:false = Ok 4000 && port ~dev:false ~tls:true = Ok 5000)
  && with_ [ ("FENNEC_PORT", "8080"); ("PORT", "5000") ] (fun () -> port ~dev:true ~tls:true = Ok 8080 && port ~dev:false ~tls:false = Ok 8080)

let%test "what is no port is told, and not taken for none" =
  with_ [ ("FENNEC_PORT", "808O"); ("PORT", "") ] (fun () -> port ~dev:false ~tls:false = Error {|FENNEC_PORT is "808O", and a port is a number from 1 to 65535|})
  && with_ [ ("FENNEC_PORT", ""); ("PORT", "0") ] (fun () -> Result.is_error (port ~dev:false ~tls:false))

let port_of socket = match Unix.getsockname socket with Unix.ADDR_INET (_, port) -> port | ADDR_UNIX _ -> 0

let%fixture beside_a_stranger address test =
  let stranger = bound ~for_both:false ~beside:false address 0 in
  Unix.listen stranger 1;
  Fun.protect ~finally:(fun () -> Unix.close stranger) (fun () -> test (port_of stranger))

let%test_unit "a port is taken when another program has it for some addresses only" =
  let is_taken port = match open_ Everywhere ~port with Ok sockets -> shut sockets; false | Error why -> why = `Port_in_use port in
  List.iter (fun address -> Hunt_unit.check (in_url address) (beside_a_stranger address is_taken)) [ Unix.inet_addr_any; Unix.inet_addr_loopback; Unix.inet6_addr_loopback; Unix.inet6_addr_any ]

let%fixture opened_ t test =
  match open_ t ~port:0 with Ok sockets -> Fun.protect ~finally:(fun () -> shut sockets) (fun () -> test sockets) | Error _ -> false

let%test "everywhere is every address of IPv4 and of IPv6" =
  opened_ Everywhere (fun sockets ->
      let port = port_of (List.hd sockets) in
      let comes address =
        let client = Unix.socket ~cloexec:true (Unix.domain_of_sockaddr (ADDR_INET (address, 0))) Unix.SOCK_STREAM 0 in
        Fun.protect ~finally:(fun () -> Unix.close client) (fun () -> Unix.connect client (ADDR_INET (address, port)); true)
      in
      comes Unix.inet_addr_loopback && comes Unix.inet6_addr_loopback && List.concat_map told sockets = [ Printf.sprintf "0.0.0.0:%d" port; Printf.sprintf "[::]:%d" port ])

let%test "a system without IPv6 has every address of IPv4" =
  let without_ipv6 ~for_both ~beside address port = if Unix.is_inet6_addr address then raise (Unix.Unix_error (EAFNOSUPPORT, "socket", "")) else bound ~for_both ~beside address port in
  let socket = everywhere ~bound:without_ipv6 ~beside:false 0 in
  Fun.protect ~finally:(fun () -> Unix.close socket) (fun () -> told socket = [ Printf.sprintf "0.0.0.0:%d" (port_of socket) ])

let%test "one address is one, and of a name's addresses those count that there are" =
  opened_ (At [ Unix.inet_addr_loopback ]) (fun sockets -> List.concat_map told sockets = [ Printf.sprintf "127.0.0.1:%d" (port_of (List.hd sockets)) ])
  && opened_ (At [ six "192.0.2.1"; Unix.inet_addr_loopback ]) (fun sockets -> List.length sockets = 1)

let%test "an address of another machine is told" =
  with_ [ ("FENNEC_HOST", "192.0.2.1") ] (fun () -> open_ (At [ six "192.0.2.1" ]) ~port:0 = Error (`Bad_plan {|FENNEC_HOST is "192.0.2.1", and that is no address of this machine|}))

let%test "the host of a url that reaches it" =
  List.map host [ Everywhere; At [ Unix.inet_addr_any ]; At [ Unix.inet6_addr_loopback; Unix.inet_addr_loopback ]; At [ six "192.168.1.5" ]; At [ six "fd00::7" ] ]
  = [ "localhost"; "localhost"; "localhost"; "192.168.1.5"; "[fd00::7]" ]
