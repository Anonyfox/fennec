(* HTTPS with a certificate of your own. [serve ~tls] serves it at port 443 and sends everybody on to there who comes
   to port 80; [Force_https] adds HSTS, so that a browser does not even ask there the next time. *)

let app =
  Paw.endpoint ~hosts:[ "example.com" ] ()
  |> Paw.use (Paw.Force_https.make ~hsts:31536000 ())
  |> Paw.get "/" (fun c -> c |> Paw.text "secure")

(* Load a PEM cert + key from disk. Other flavors: [of_pem ~cert ~key] from in-memory strings,
   or [server_of_chains [c1; c2]] to present several certs and let SNI pick one per host. *)
let tls = Paw.Tls_termination.of_files ~cert:"/etc/ssl/example.com.pem" ~key:"/etc/ssl/example.com.key"

let () = Paw.serve ~tls [ app ]

(* For local testing without real cert files, drop ~tls and run with FENNEC_DEV_TLS=1 — serve then
   uses a self-signed localhost cert in dev, so Force_https / HSTS behave exactly as they will here. *)
