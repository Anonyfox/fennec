(* Trails — the API-service archetype: a link shortener + click stats with NO web UI at all (see
   CONCEPT.md). The consumer is curl, a script, or another program; the surface is versioned JSON
   under /v1 plus the redirect itself (/t/:slug — the product). This file IS the whole service:
   the endpoint, its paws, and the routes.

   `fennec dev` discovers this file because it calls Fennec.serve. *)

let api =
  Paw.endpoint ~name:"api" ~hosts:[ "*" ] ()
  (* /healthz answers before anything else — probes never touch the app *)
  |> Paw.prepend (Paw.Health.make ())
  |> Paw.pipe [ Paw.Logger.make (); Paw.Body_limit.make ~max_bytes:65_536 () ]

(* ~on_error is the one funnel: EVERY error that escapes a handler — the framework's own 404/405/
   timeout/500 included — answers in the same machine-readable JSON envelope, {"error","status"}
   (the 405 keeps its Allow header). An API never renders an HTML error page. *)
let () = Fennec.serve ~on_error:Paw.Server.json_on_error [ api ]
