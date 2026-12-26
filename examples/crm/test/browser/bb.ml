(* The demo staff sign in at the door, once each, and go where they are headed — hydrated (the socket open) when
   that is the book; a server form page (/new, /import) ships no JavaScript, so there is nothing to wait for. *)
open Hunt.Browser
module E2e = Fennec_e2e.Make (Hunt)

let sign_in ?(at = "/") who page =
  page
  |> remembered who (fun page ->
         page
         |> goto "/login"
         |> fill "input[name=login]" who
         |> fill "input[name=password]" "open-sesame"
         |> click "form[data-login] button[type=submit]"
         |> wait_visible "header.chrome")
  |> goto at
  |> wait_visible "header.chrome"
  |> fun page -> if String.length at >= 4 && (String.sub at 0 4 = "/new" || String.sub at 0 4 = "/imp") then page else E2e.hydrated page

