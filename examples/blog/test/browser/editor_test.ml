(* The author's desk, end to end in a real headless Chrome over CDP — the flow the CONCEPT pencils in:
   sign in → type → the live Markdown preview updates → publish → the dispatch lands on the desk list
   (live, pushed over /ddp) AND serves on the public press. The desk answers on admin.localhost and the
   press on the default host, so [goto ~host:"admin.localhost"] retargets it (the browser twin of the http
   cut's ~host). Drafts-never-leak is pinned too: a piece kept as a draft shows on the desk but 404s
   publicly. *)
open Fennec_hunt.Live

(* sign in to the desk — a plain server-rendered form, no JS needed to authenticate *)
let sign_in page =
  page
  |> goto ~host:"admin.localhost" "/login"
  |> fill "input[name=username]" "vera"
  |> fill "input[name=password]" "correct-horse"
  |> click "button[type=submit]"
  |> expect_text ".desk-head h1" "Articles" (* redirected to the signed-in desk home *)

let%browser "sign in → type → preview → publish → live on the desk and the public press" = fun page ->
  sign_in page
  (* open a blank editor and let the client hydrate (the socket + the Save handler) *)
  |> goto ~host:"admin.localhost" "/new"
  |> hydrated
  (* type → the preview re-renders through the SAME markdown renderer that ships the article *)
  |> fill ".ed-title" "A Browser-Made Dispatch"
  |> fill ".ed-body" "# Filed\n\nStraight from **Chromium**."
  |> expect_text ".ed-preview .prose" "Filed"
  |> expect_text ".ed-preview .prose strong" "Chromium"
  (* a new article starts as a draft; uncheck "keep as draft" to publish (the controlled checkbox drives
     the draft signal), then Save writes draft:false via the authorized method over /ddp *)
  |> expect_checked ".ed-check input[type=checkbox]"
  |> click ".ed-check input[type=checkbox]"
  |> expect_unchecked ".ed-check input[type=checkbox]"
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
  |> goto ~host:"admin.localhost" "/new"
  |> hydrated
  |> fill ".ed-title" "A Quiet Draft"
  |> fill ".ed-body" "Not for the public yet."
  |> expect_checked ".ed-check input[type=checkbox]" (* leave it CHECKED — this stays private *)
  |> click ".ed-save"
  |> expect_text ".desk-list" "A Quiet Draft" (* visible on the authenticated desk (drafts included) *)
  (* the public press must 404 it — the classic CMS leak, pinned in a real browser *)
  |> goto "/post/a-quiet-draft"
  |> expect_text ".notfound" "No such dispatch"
  |> ignore
