(* Sandpaw Coffee, one endpoint. Its pages are in web/apps/sandpaw/. *)

let main =
  Paw.endpoint ~name:"main" ~hosts:[ "*" ] ()
  |> Paw.pipe
       [ (* one address for each page: `//` and a slash at the end are taken out *)
         Paw.Normalize_path.make ();
         Paw.Logger.make ();
         Paw.Security_headers.make ();
         Fennec.static ~name:"webroot" ~assets:Assets.lookup;
         (* only the form needs to know a visitor again, so no other page sets a cookie *)
         Paw.under [ "/contact" ] (Paw.seq [ Paw.Session.make (); Paw.Csrf.make () ]) ]
  |> Fennec.apps [ Pages.Routes.sandpaw ]

let () = Fennec.serve [ main ]
