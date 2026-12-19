(* The server-rendered shell over a LIVE server. Yipchat is one live SPA: the SSR frame is the signed-out
   join form — the same for everyone, so it is cacheable and never personal — and everything past it rides
   the /ddp socket (proven in ../browser/). Here: the shell renders, it carries no one's data, and an unknown
   path is a real 404. *)
open Fennec_hunt.Http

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
