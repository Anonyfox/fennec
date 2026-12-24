(* Certificates that are ordered while a server runs: real servers, each a process of its own, on a machine that has nothing yet, with
   an authority that is made up (see authority.ml). What takes days is tested beside the code, in tls/certificates.ml. *)

let failed = ref false
let check what ok = Printf.printf "%s %s\n%!" (if ok then "  ok  " else "FAILED") what; if not ok then failed := true

(* ──── a server ──── *)

let app names = Paw.endpoint ~name:"web" ~hosts:names () |> Paw.get "/hello" (fun c -> Paw.Conn.text c ("hello over " ^ Paw.Conn.scheme c))

(* for these names, or for any, of which one is approved of when somebody comes for it *)
let serve directory names =
  let on_demand = if String.starts_with ~prefix:"?" names then Some (fun name -> "?" ^ name = names) else None in
  let hosts = if on_demand = None then String.split_on_char ',' names else [ "*" ] in
  Paw.serve ~acme:(Paw.Acme.auto ~directory ?on_demand ()) [ app hosts ]

let free_port () =
  let socket = Unix.socket ~cloexec:true PF_INET SOCK_STREAM 0 in
  Fun.protect ~finally:(fun () -> Unix.close socket) @@ fun () ->
  Unix.bind socket (ADDR_INET (Unix.inet_addr_loopback, 0));
  match Unix.getsockname socket with ADDR_INET (_, port) -> port | ADDR_UNIX _ -> assert false

type server = { pid : int; https : int; plain : int; log : string }

type world = { env : Eio_unix.Stdenv.base; authority : Authority.t; top : string }

let begin_ ?(kind = "production") ?plain world ~folder names =
  let https = free_port () and plain = match plain with Some port -> port | None -> free_port () in
  let log = Filename.concat world.top (Printf.sprintf "%d.log" https) in
  let out = Unix.openfile log [ O_WRONLY; O_CREAT; O_CLOEXEC ] 0o600 in
  let set = [ ("FENNEC_ENV", kind); ("FENNEC_HOST", "127.0.0.1"); ("FENNEC_PORT", string_of_int https); ("FENNEC_HTTP_PORT", string_of_int plain); ("FENNEC_ACME_DIR", Filename.concat world.top folder) ] in
  let others = List.filter (fun line -> not (String.starts_with ~prefix:"FENNEC_" line || String.starts_with ~prefix:"HUNT_" line)) (Array.to_list (Unix.environment ())) in
  let vars = Array.of_list (List.map (fun (name, value) -> name ^ "=" ^ value) set @ others) in
  let pid = Unix.create_process_env Sys.executable_name [| Sys.executable_name; "serve"; Authority.directory world.authority; String.concat "," names |] vars Unix.stdin out out in
  Unix.close out;
  { pid; https; plain; log }

let end_ ?(how = Sys.sigterm) server =
  Unix.kill server.pid how;
  ignore (Eio_unix.run_in_systhread (fun () -> Unix.waitpid [] server.pid))

let log server = In_channel.with_open_bin server.log In_channel.input_all
let says server words = Hunt_unit.contains (log server) words

(* ──── a visitor ──── *)

let ask world ?over ~port ~host path =
  Eio.Switch.run @@ fun sw ->
  let flow = Eio.Net.connect ~sw (Eio.Stdenv.net world.env) (`Tcp (Eio.Net.Ipaddr.V4.loopback, port)) in
  let ask flow =
    Eio.Flow.copy_string (Printf.sprintf "GET %s HTTP/1.1\r\nHost: %s\r\nConnection: close\r\n\r\n" path host) flow;
    Eio.Flow.read_all flow
  in
  match over with None -> ask flow | Some client -> ask (Tls_eio.client_of_flow client ~host:(Domain_name.host_exn (Domain_name.of_string_exn host)) flow)

(* Only what the authority has signed for this name is good enough. *)
let visit world server host =
  let trusts = X509.Authenticator.chain_of_trust ~time:(fun () -> Some (Ptime_clock.now ())) [ world.authority.itself ] in
  let client = Result.get_ok (Tls.Config.client ~authenticator:trusts ()) in
  match ask world ~over:client ~port:server.https ~host "/hello" with
  | answer -> if String.ends_with ~suffix:"hello over https" answer then Ok () else Error answer
  | exception (Eio.Cancel.Cancelled _ as e) -> raise e
  | exception e -> Error (Printexc.to_string e)

let within world seconds what is_so =
  let clock = Eio.Stdenv.clock world.env in
  let rec look () = is_so () || (Eio.Time.sleep clock 0.05; look ()) in
  let is_so = match Eio.Time.with_timeout clock seconds (fun () -> Ok (look ())) with Ok so -> so | Error `Timeout -> false in
  check what is_so

let is_served world server host = within world 30. (Printf.sprintf "%s is served" host) (fun () -> visit world server host = Ok ())

(* ──── what is to be so ──── *)

let on_a_new_machine world =
  let folder = "a/new/machine" in
  let first = begin_ world ~folder [ "a.test"; "b.test" ] in
  world.authority.looks_at <- first.plain;
  world.authority.stale <- 2;
  is_served world first "a.test";
  is_served world first "b.test";
  check "each has an order" (Authority.ordered world.authority = [ "a.test"; "b.test" ]);
  check "the log says where, and until when"
    (List.for_all (says first) [ "with plain HTTP is sent there"; "a.test has no certificate yet"; "a.test has a certificate until "; "b.test has a certificate until " ]);
  let plain = ask world ~port:first.plain ~host:(Printf.sprintf "a.test:%d" first.plain) "/hello?a=1" in
  check "plain HTTP leads to https" (Hunt_unit.contains plain "308" && Hunt_unit.contains plain (Printf.sprintf "https://a.test:%d/hello?a=1" first.https));
  let folder_ = Filename.concat world.top folder in
  let kept = Array.to_list (Sys.readdir folder_) in
  let has ending = List.exists (String.ends_with ~suffix:ending) kept in
  check "account and certificates are kept, and nothing of the proofs" (has "account.pem" && has "a.test.pem" && has "b.test.pem" && not (has ".challenge"));
  check "with keys on a curve, which cost least"
    (let key name = X509.Private_key.decode_pem (In_channel.with_open_bin (Filename.concat folder_ name) In_channel.input_all) in
     List.for_all (fun name -> match key name with Ok (`P256 _) -> true | _ -> false) (List.filter (String.ends_with ~suffix:".test.pem") kept));
  check "for their owner alone" ((Unix.stat folder_).st_perm = 0o700 && List.for_all (fun name -> (Unix.stat (Filename.concat folder_ name)).st_perm = 0o600) kept);
  end_ first;
  let second = begin_ world ~folder [ "a.test"; "b.test" ] in
  is_served world second "a.test";
  check "the next start needs no order" (List.length world.authority.orders = 2 && not (says second "no certificate"));
  end_ second

let two_at_once world =
  let one = begin_ world ~folder:"two" [ "a.test" ] and other = begin_ world ~folder:"two" [ "a.test" ] in
  world.authority.looks_at <- one.plain;
  is_served world one "a.test";
  is_served world other "a.test";
  check "of two that begin at once one orders" (Authority.ordered world.authority = [ "a.test" ]);
  check "with one account" (Hashtbl.length world.authority.accounts = 1);
  List.iter end_ [ one; other ]

let one_that_is_killed world =
  let asked, resolve = Eio.Promise.create () in
  world.authority.check <- (fun _ -> ignore (Eio.Promise.try_resolve resolve ()); Eio.Fiber.await_cancel ());
  let first = begin_ world ~folder:"killed" [ "a.test" ] in
  world.authority.looks_at <- first.plain;
  Eio.Promise.await asked;
  end_ ~how:Sys.sigkill first;
  world.authority.check <- (fun _ -> Ok ());
  let second = begin_ world ~folder:"killed" ~plain:first.plain [ "a.test" ] in
  within world 30. "one that was killed while it ordered holds nobody up" (fun () -> visit world second "a.test" = Ok ());
  end_ second

let one_that_cannot_be_checked world =
  world.authority.check <- (function "wrong.test" -> Error "no A record for wrong.test" | _ -> Ok ());
  let server = begin_ world ~folder:"wrong" [ "wrong.test"; "a.test" ] in
  world.authority.looks_at <- server.plain;
  is_served world server "a.test";
  within world 30. "why the other is not, and when it is tried again" (fun () ->
      says server "no certificate for wrong.test yet, the next try is in 30 s: the authority could not check the name: no A record for wrong.test. http://wrong.test has to lead to this server");
  check "its visitors get no certificate of another" (Result.is_error (visit world server "wrong.test"));
  end_ server

let without_the_plain_port world =
  let socket = Unix.socket ~cloexec:true PF_INET SOCK_STREAM 0 in
  Unix.bind socket (ADDR_INET (Unix.inet_addr_loopback, 0));
  Unix.listen socket 1;
  let taken = match Unix.getsockname socket with ADDR_INET (_, port) -> port | ADDR_UNIX _ -> assert false in
  let before = begin_ world ~folder:"taken" [ "a.test" ] in
  world.authority.looks_at <- before.plain;
  is_served world before "a.test";
  end_ before;
  let server = begin_ world ~folder:"taken" ~plain:taken [ "a.test" ] in
  is_served world server "a.test";
  check "a server without the port of plain HTTP says so, and serves all the same" (says server (Printf.sprintf "https: port %d is in use by another program" taken));
  Unix.close socket;
  end_ server

let for_whoever_comes world =
  let server = begin_ world ~folder:"customers" [ "?shop.test" ] in
  world.authority.looks_at <- server.plain;
  within world 30. "a customer's name has its certificate when somebody comes for it" (fun () -> visit world server "shop.test" = Ok ());
  check "and no other name has" (Result.is_error (visit world server "other.test") && Authority.ordered world.authority = [ "shop.test" ]);
  end_ server

let a_wildcard world =
  let records = world.authority.records in
  let order ?dns name =
    Paw.Acme_client.obtain ~net:(Eio.Stdenv.net world.env) ~clock:(Eio.Stdenv.clock world.env) ?dns ~directory:(Authority.directory world.authority)
      ~account_key:(X509.Private_key.generate ~bits:2048 `RSA) ~show:(fun _ -> check "no proof over HTTP" false) name
  in
  let dns ~name ~value = Hashtbl.replace records name value; fun () -> Hashtbl.remove records name in
  let names pem = match X509.Certificate.decode_pem_multiple pem with Ok (own :: _) -> X509.Host.Set.cardinal (X509.Certificate.hostnames own) | _ -> 0 in
  check "a wildcard is proven through the DNS" (match order ~dns "*.a.test" with Ok pem -> names pem = 1 | Error _ -> false);
  check "and nothing of the proof stays there" (Hashtbl.length records = 0);
  check "without a provider the reason says what is missing" (match order "*.a.test" with Error { why; checked = false; _ } -> Hunt_unit.contains why "~dns_provider" | _ -> false)

let in_development world =
  let server = begin_ ~kind:"development" world ~folder:"development" [ "a.test" ] in
  within world 30. "in development it is plain HTTP" (fun () ->
      match ask world ~port:server.https ~host:"a.test" "/hello" with answer -> String.ends_with ~suffix:"hello over http" answer | exception Eio.Io _ -> false);
  check "and nothing is ordered or kept" (world.authority.orders = [] && not (Sys.file_exists (Filename.concat world.top "development")));
  end_ server

(* ──── the test ──── *)

let rec remove path =
  if Sys.is_directory path then (Array.iter (fun name -> remove (Filename.concat path name)) (Sys.readdir path); Sys.rmdir path) else Sys.remove path

let () =
  match Sys.argv with
  | [| _; "serve"; directory; names |] -> serve directory names
  | _ ->
    let top = Filename.temp_dir "paw-certificates" "" in
    at_exit (fun () -> remove top);
    Eio_main.run @@ fun env ->
    let net = Eio.Stdenv.net env in
    let with_an_authority test =
      Eio.Switch.run @@ fun sw ->
      let port = free_port () in
      let authority = Authority.make ~net ~port in
      let router = match Paw.Host_router.build [ ("authority", [ "*" ], Authority.endpoint authority) ] with Ok router -> router | Error _ -> assert false in
      let ready, listens = Eio.Promise.create () in
      Unix.putenv "FENNEC_HOST" "127.0.0.1";
      Unix.putenv "FENNEC_PORT" (string_of_int port);
      Eio.Fiber.fork_daemon ~sw (fun () -> ignore (Paw.Server.run ~dev:false ~parallelism:1 ~on_listen:(Eio.Promise.resolve listens) ~env router); `Stop_daemon);
      ignore (Eio.Promise.await ready);
      test { env; authority; top }
    in
    List.iter with_an_authority [ on_a_new_machine; two_at_once; one_that_is_killed; one_that_cannot_be_checked; without_the_plain_port; for_whoever_comes; a_wildcard; in_development ];
    exit (if !failed then 1 else 0)
