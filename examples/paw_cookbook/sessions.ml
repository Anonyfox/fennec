(* A stateful web app: signed-cookie sessions, CSRF protection, static asset serving from ./public,
   and a plain response cookie — note the pipe: set the cookie, then answer. Session and CSRF sign with
   keys derived from the app secret, FENNEC_SECRET (Paw.Secret: required in production, ephemeral in
   dev) — no secret in the source. *)

let app =
  Paw.endpoint ()
  |> Paw.use (Paw.Logger.make ())
  |> Paw.use (Paw.Session.make ())
  |> Paw.use (Paw.Csrf.make ())
  |> Paw.use (Paw.Static.make (Paw.Static.Dir "./public"))
  |> Paw.get "/" (fun c -> c |> Paw.set_cookie ~max_age:86400 "seen" "1" |> Paw.html "<h1>welcome</h1>")
  |> Paw.post "/login" (fun c -> c |> Paw.redirect "/")

let () = Paw.serve [ app ]
