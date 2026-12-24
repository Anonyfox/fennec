(* One order at a real server of that kind: Pebble, which Let's Encrypt has made for tests. It is not run by itself, for it needs that
   server, which looks for the proof at port 5002 of the name:

     docker run --rm -d -p 14000:14000 -e PEBBLE_VA_NOSLEEP=1 ghcr.io/letsencrypt/pebble
     PEBBLE=https://localhost:14000/dir PEBBLE_NAME=host.docker.internal dune exec paw/test/with_pebble.exe *)

let from_environment name ~otherwise = Option.value (Sys.getenv_opt name) ~default:otherwise

let () =
  let directory = from_environment "PEBBLE" ~otherwise:"https://localhost:14000/dir" and name = from_environment "PEBBLE_NAME" ~otherwise:"host.docker.internal" in
  let shown = ref "" in
  let looks = Paw.endpoint () |> Paw.get "/.well-known/acme-challenge/:token" (fun c -> Paw.Conn.text c !shown) in
  let router = match Paw.Host_router.build [ ("looks", [ "*" ], looks) ] with Ok router -> router | Error _ -> assert false in
  Unix.putenv "FENNEC_PORT" (from_environment "PEBBLE_HTTP_PORT" ~otherwise:"5002");
  Mirage_crypto_rng_unix.use_default ();
  Paw.Server.main @@ fun env ->
  let order _ =
    (* its own certificate is one that nobody trusts *)
    let authenticator ?ip:_ ~host:_ _ = Ok None in
    match
      Paw.Acme_client.obtain ~net:(Eio.Stdenv.net env) ~clock:(Eio.Stdenv.clock env) ~authenticator ~directory ~account_key:(X509.Private_key.generate ~bits:2048 `RSA)
        ~email:"test@example.com" ~show:(( := ) shown) name
    with
    | Ok pem ->
      let several = List.length (Result.get_ok (X509.Certificate.decode_pem_multiple pem)) in
      Printf.printf "%s has a certificate, with %d in all up to the authority\n%!" name several;
      exit 0
    | Error { why; _ } -> Printf.printf "no certificate for %s: %s\n%!" name why; exit 1
  in
  ignore (Paw.Server.run ~dev:false ~on_listen:order ~env router)
