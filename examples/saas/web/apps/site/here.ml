(* Links into the app — the other endpoint (app.localhost in development), wherever it is deployed. *)
let app path = Paw.Url.absolute ~endpoint:"app" path
