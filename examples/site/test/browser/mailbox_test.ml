(* The framework's dev mailbox, end to end in a real browser. The app writes NO mailbox code: in dev,
   Fennec.serve captures every DELIVERED mail and serves /_fennec/mailbox on each endpoint. Open it, trigger
   a server-side send, and the open page refreshes itself with the new message — headers, the clickable
   text body, and the HTML body (rendered by Fur_email from a [%%style] component) in a sandboxed frame. *)
open Fennec_hunt.Live

let%browser "dev mailbox: a sent email lands live, with its headers and a sandboxed HTML body" = fun page ->
  page
  |> goto "/_fennec/mailbox"
  |> eval "fetch('/dev/send-test-mail')" (* trigger a server-side send *)
  |> expect_text "nav a .s" "Welcome to Fennec" (* the open page picks it up without a manual reload *)
  |> click "nav a"
  |> expect_text "dl" "you@example.com" (* the rendered recipient header *)
  |> expect_present "iframe[sandbox][src$='/html']"
  |> expect_present "pre"
  |> ignore
