(* The request a storefront page is rendering, read the server way. This is a STATIC app (main.mlx:
   [let static = true]): its pages run only on the server — no bundle, no client copy — so a page reads
   the session, the signed-in user and the database directly, like a PHP or Rails view. *)

let signed_in () = Fennec.Accounts.me () <> None

(* the cart, priced against the live catalog *)
let cart () = Pack.price (Pack.current ())

(* a JSON string literal — for the JSON-LD the product page embeds *)
let json_string s =
  let b = Buffer.create (String.length s + 2) in
  Buffer.add_char b '"';
  String.iter
    (function
      | '"' -> Buffer.add_string b "\\\"" | '\\' -> Buffer.add_string b "\\\\" | '\n' -> Buffer.add_string b "\\n"
      | '<' -> Buffer.add_string b "\\u003c" (* never close the <script> early *)
      | c when Char.code c < 0x20 -> Buffer.add_string b (Printf.sprintf "\\u%04x" (Char.code c))
      | c -> Buffer.add_char b c)
    s;
  Buffer.add_char b '"';
  Buffer.contents b

(* where the shop lives, for canonical / Open Graph / JSON-LD URLs *)
let site () = Paw.Url.base ()

(* a timestamp as its calendar day, "2026-12-19" (UTC) *)
let day t =
  let tm = Unix.gmtime t in
  Printf.sprintf "%04d-%02d-%02d" (tm.tm_year + 1900) (tm.tm_mon + 1) tm.tm_mday
