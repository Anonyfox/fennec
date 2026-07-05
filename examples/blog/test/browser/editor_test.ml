(* The author's desk, end to end in a real headless Chrome over CDP — the flow the CONCEPT pencils in:
   sign in → type → the live Markdown preview updates → publish → the dispatch lands on the desk list
   (live, pushed over /ddp) AND serves on the public press. The desk answers on admin.localhost and the
   press on the default host, so this one test spans BOTH endpoints of the app. Drafts-never-leak is pinned
   too: a piece kept as a draft shows on the desk but 404s publicly. *)
open Fennec_hunt.Live

(* wait for the Fur client to finish hydrating (an app-agnostic flag set by the runtime) — the Save
   handler and the /ddp socket only exist after this *)
let hydrated p = p |> wait_for ~descr:"hydration" "window.__fur_hydrated === true"

(* the desk is a virtual host. The harness hands us http://localhost:PORT; Chrome maps *.localhost to
   loopback and Paw matches the Host minus its port, so we just splice the subdomain in. *)
let admin (page : page) path = "http://admin." ^ String.sub page.base_url 7 (String.length page.base_url - 7) ^ path

(* sign in to the desk — a plain server-rendered form, no JS needed to authenticate *)
let sign_in page =
  page
  |> goto (admin page "/login")
  |> fill "input[name=username]" "vera"
  |> fill "input[name=password]" "correct-horse"
  |> click "button[type=submit]"
  |> expect_text ".desk-head h1" "Articles" (* redirected to the signed-in desk home *)

let%browser "sign in → type → preview → publish → live on the desk and the public press" = fun page ->
  sign_in page
  (* open a blank editor and let the client hydrate (the socket + the Save handler) *)
  |> goto (admin page "/new")
  |> hydrated
  (* type → the preview re-renders through the SAME markdown renderer that ships the article *)
  |> fill ".ed-title" "A Browser-Made Dispatch"
  |> fill ".ed-body" "# Filed\n\nStraight from **Chromium**."
  |> expect_text ".ed-preview .prose" "Filed"
  |> expect_text ".ed-preview .prose strong" "Chromium"
  (* uncheck "keep as draft" → publish. The controlled checkbox drives the draft signal (and the button
     label): unchecking flips it to false, so Save writes draft:false via the authorized method over /ddp. *)
  |> click ".ed-check input[type=checkbox]"
  |> expect_js ~descr:"draft box is now unchecked (publishing)" "!document.querySelector('.ed-check input[type=checkbox]').checked"
  |> click ".ed-save"
  (* the editor routes back to the desk list, where the live publication already has the new article *)
  |> expect_text ".desk-list" "A Browser-Made Dispatch"
  (* …and it now serves on the PUBLIC press — published, so it crosses the wire; slug derived from title *)
  |> goto "/post/a-browser-made-dispatch"
  |> expect_text ".post-title" "A Browser-Made Dispatch"
  |> expect_text ".prose strong" "Chromium"
  |> ignore

let%browser "a piece kept as a draft shows on the desk but never leaks to the public press" = fun page ->
  sign_in page
  |> goto (admin page "/new")
  |> hydrated
  |> fill ".ed-title" "A Quiet Draft"
  |> fill ".ed-body" "Not for the public yet."
  (* leave "keep as draft" CHECKED — this stays private *)
  |> click ".ed-save"
  |> expect_text ".desk-list" "A Quiet Draft" (* visible on the authenticated desk (drafts included) *)
  (* the public press must 404 it — the classic CMS leak, pinned in a real browser *)
  |> goto "/post/a-quiet-draft"
  |> expect_text ".notfound" "No such dispatch"
  |> ignore
