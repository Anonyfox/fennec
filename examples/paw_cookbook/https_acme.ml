(* HTTPS without a file of a certificate: [serve ~acme] orders one of Let's Encrypt for each host that the endpoints name, and a new
   one in good time, while the server runs. The names have to lead to this machine, at the ports 80 and 443. *)

let app =
  Paw.endpoint ~hosts:[ "example.com"; "www.example.com" ] ()
  |> Paw.use (Paw.Logger.make ())
  |> Paw.get "/" (fun c -> c |> Paw.html "<h1>https, automatically</h1>")

(* The certificates have to outlive the server: in a container this folder is a volume. *)
let acme = Paw.Acme.auto ~email:"ops@example.com" ~store:(Paw.Cert_store.file ~dir:"/var/lib/myapp/acme") ()

let () = Paw.serve ~acme [ app ]

(* In development nothing is ordered, and this is plain HTTP. To try what only happens with https, such as Secure cookies, HSTS and
   redirects, run it with FENNEC_DEV_TLS=1: it makes a certificate for localhost by itself, which a browser warns of. *)
