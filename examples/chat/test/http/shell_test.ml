(* The server-rendered shell over a LIVE server. Yipchat is one live SPA: the SSR frame is the signed-out
   join form — the same for everyone, so it is cacheable and never personal — and everything past it rides
   the DDP socket (proven in ../browser/). Here: the shell renders, it carries no one's data, and an unknown
   path is a real 404. *)
open Hunt.Http

let%http "the shell is the signed-out join form, and unknown paths are real 404s" =
 fun () ->
  check "GET / renders the join form under the app's title" (fun () ->
      get "/"
        ~expect:
          [ status 200; is_html; body_contains ">Yipchat</title>"; body_contains "Every den gets a room";
            body_contains {|placeholder="handle"|} ]);

  (* (the stylesheet is inlined, so assert on rendered MARKUP — a class attribute, a placeholder — not on
     bare class names, which the CSS carries) *)
  check "the shell is anonymous — no room, no composer, no handle is rendered into it" (fun () ->
      get "/" ~expect:[ status 200; body_not_contains {|class="room-view"|}; body_not_contains "Howl into #" ]);

  check "an unknown path is a real 404" (fun () ->
      get "/no/such/den" ~expect:[ status 404; body_contains "Not found" ])

let%http "whoever asks for German gets it, and everybody else what the code says" =
 fun () ->
  let german = [ ("accept-language", "de-CH,de;q=0.9,en;q=0.5") ] in
  check "the page, and what its script will say" (fun () ->
      get "/" ~headers:german
        ~expect:
          [ status 200; body_contains {|<html lang="de"|}; body_contains "Jeder Bau hat seinen Raum"; body_contains {|placeholder="Passwort"|}; body_contains {|src="/_apps/den/de.js"|};
            header_contains "vary" "Accept-Language" ]);
  check "that script is there" (fun () -> get "/_apps/den/de.js" ~expect:[ status 200; body_contains "schreibt" ]);
  check "no other language has a script that nobody needs" (fun () ->
      get "/" ~headers:[ ("accept-language", "fr") ] ~expect:[ status 200; body_contains {|<html lang="en"|}; body_contains "Every den gets a room"; body_not_contains "de.js" ]);
  check "a page that is not there" (fun () -> get "/no/such/den" ~headers:german ~expect:[ status 404; body_contains "Unter <code>/no/such/den</code> ist keine Seite." ])

let%http "it installs: a manifest, a service worker, icons, and the shell links them" =
 fun () ->
  check "the manifest names the app, its colours and both icons" (fun () ->
      get "/manifest.webmanifest"
        ~expect:
          [ status 200; body_contains {|"name":"Yipchat"|}; body_contains {|"theme_color":"#c25b34"|};
            body_contains "/icon-192.png"; body_contains "/icon-512.png" ]);

  check "the service worker precaches the app bundle and icons" (fun () ->
      get "/sw.js"
        ~expect:[ status 200; body_contains "/_apps/den/main.js"; body_contains "/_apps/den/main.css"; body_contains "/_apps/den/de.js"; body_contains "/icon-512.png" ]);

  check "the shell links the manifest and registers the worker" (fun () ->
      get "/" ~expect:[ status 200; body_contains {|rel="manifest"|}; body_contains "serviceWorker.register" ]);

  check "the icons are served" (fun () ->
      get "/icon-512.png" ~expect:[ status 200; header_contains "content-type" "image/png" ])
