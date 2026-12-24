(* What a browser hands over as JSON is what the routes take: nothing here knows of bytes and base64url. *)

let () =
  Hunt.app
    (Hunt.App.command ~env:(fun port -> [ ("FENNEC_PORT", string_of_int port) ]) (fun _ -> [ "./server.exe" ]))

let () = Hunt.Browser.optional ()

open Hunt.Browser

let said what page = page |> expect_text "#said" what
let who name page = page |> goto "/who" |> expect_text "body" name |> goto "/"
let does button answer page = page |> click ("button=" ^ button) |> said answer
let calls path page = page |> eval ("fetch('" ^ path ^ "', { method: 'POST' })") |> ignore; page

let%browser "a passkey is added, signs in, is a second factor, and opens nothing once it is taken out" = fun page ->
  page |> passkeys |> goto "/"
  |> calls "/enter" |> who "ada"
  |> does "Add a passkey" "done"
  (* the device has one for this account *)
  |> does "Add a passkey" "InvalidStateError"
  |> calls "/leave" |> who "nobody"
  |> does "Sign in" "done" |> who "ada"
  |> calls "/leave" |> calls "/lock"
  |> does "Password, then passkey" "done" |> who "ada"
  |> calls "/remove"
  |> calls "/leave"
  |> does "Sign in" "refused" |> who "nobody"
  |> ignore
