(* The demo staff sign in at the door and land where they were headed — hydrated (the socket open) when
   that is the book; a server form page (/new, /import) ships no JavaScript, so there is nothing to wait for. *)
open Fennec_hunt.Live

(* a path, as one query value *)
let encode s =
  String.concat "" (List.map (fun c -> match c with 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | '_' | '.' | '/' -> String.make 1 c | c -> Printf.sprintf "%%%02X" (Char.code c)) (List.of_seq (String.to_seq s)))

let sign_in ?(at = "/") who page =
  page
  |> goto ("/login?next=" ^ encode at)
  |> fill "input[name=login]" who
  |> fill "input[name=password]" "open-sesame"
  |> click "form[data-login] button[type=submit]"
  |> wait_visible "header.chrome"
  |> fun page -> if String.length at >= 4 && (String.sub at 0 4 = "/new" || String.sub at 0 4 = "/imp") then page else hydrated page

