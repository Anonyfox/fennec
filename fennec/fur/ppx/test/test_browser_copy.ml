(* What the browser gets of a file that has a part for the server: never the word "secret", and all that its own part needs. *)

open Compiled

(* [keeps] stands in the browser's copy; no secret does; the server has all of it *)
let is_clean ?(keeps = []) kind path text =
  let browser = in_the_browser kind path text and server = on_the_server kind path text in
  let wrong =
    (if contains browser "secret" then [ "has a secret" ] else [])
    @ (if is_refused browser || is_refused server then [ "is refused" ] else [])
    @ (if contains server "secret" then [] else [ "is without its secret on the server" ])
    @ List.filter_map (fun part -> if contains browser part then None else Some ("lacks " ^ part)) keeps
  in
  if wrong <> [] then Printf.eprintf "%s\n  %s\nthe browser gets:\n%s\n" text (String.concat ", " wrong) browser;
  wrong = []

(* the browser's copy is not made at all, and the message says [that] *)
let is_told ~that kind path text =
  let browser = in_the_browser kind path text in
  let told = is_refused browser && contains browser that in
  if not told then Printf.eprintf "%s\nthe browser gets:\n%s\n" text browser;
  told

(* ---- a method ---- *)

let method_ ?keeps text = is_clean ?keeps Method "web/methods/add_note.mlx" text

let%test "of a method the browser gets the call, and what its guess uses" =
  method_ ~keeps:[ {|Pulse.method_ "add_note"|}; "let shorten"; "let longest" ]
    {|let key = "sk-secret"
module Signer = struct let pepper = "pepper-secret" end
let sign text = Signer.pepper ^ key ^ text
let () = Setup.once "setup-secret"
let longest = 10
let shorten text = String.sub text 0 longest
let add_note (text : string) : Note.t = Note.create { Note.id = ""; text = sign (shorten text) }
let%authorize add_note text = if text = "secret" then Pulse.forbidden ~reason:"secret" ()
let%optimistic add_note text = Note.create { Note.id = ""; text = shorten text }|}

let%test "of a method written by hand the browser gets the call" =
  List.for_all
    (method_ ~keeps:[ {|Pulse.method_ "add_note"|} ])
    [
      {|let add_note = Pulse.method_ "add_note" ~args ~result ~server:(fun _ _ -> "sk-secret") ()|};
      {|let add_note = Pulse.method_ "add_note" ~args ~result ?server:(Some (fun _ _ -> "sk-secret")) @@ ()|};
      {|let server _ _ = "sk-secret" let add_note = (Pulse.method_ "add_note" ~args ~result) ~server ()|};
    ]

let%test "nothing beside a method goes along unless the call needs it, also what is included or opened" =
  method_
    {|include struct let key = "sk-secret" end
open struct let pepper = "pepper-secret" end
module rec A : sig val a : string end = struct let a = "secret" end and B : sig end = struct end
class api = object val key = "sk-secret" end
external ask : unit -> string = "secret"
let unused = "secret"
let add_note (text : string) : string = text|}

let%test "a second way to a handler is an error" =
  is_told ~that:"Write the call directly" Method "web/methods/add_note.mlx"
    {|let declare = Pulse.method_ let other = declare "other" ~args ~result ~server:(fun _ _ -> "sk-secret") ()
let add_note (text : string) : string = text
let%optimistic add_note text = Pulse.call other text|}

let%test "a module that the guess needs and whose signature holds a secret in it is an error" =
  is_told ~that:"the module's signature would keep it" Method "web/methods/add_note.mlx"
    {|module Text : sig val shorten : string -> string end = struct let key = "sk-secret" let shorten text = text end
let add_note (text : string) : string = text
let%optimistic add_note text = Note.add (Text.shorten text)|}

(* ---- a handler ---- *)

let handler ?keeps text = is_clean ?keeps Handler "web/handlers/greet.mlx" text
let payload = {|type t = { who : string } let codec = Sift.greet let view (p : t) = Fur.text (hello p.who) |}

let%test "of a handler the browser gets the view and what it uses" =
  List.for_all
    (fun load -> handler ~keeps:[ "let view"; "let hello"; "let codec"; "let boot" ] ({|let key = "sk-secret" let hello who = "Hello, " ^ who |} ^ payload ^ load))
    [
      "let load conn = render { who = ask conn key }";
      "let guard conn = check key conn let load = fun conn -> guard conn";
      "let load : Conn.t -> t outcome = function conn -> render { who = key }";
      "and load conn = render { who = key }";
      "module Load = struct let load conn = render { who = key } end let load = Load.load";
    ]

let%test "a Data.local in a handler's view leaves its fetcher on the server too" =
  handler ~keeps:[ "local_client" ]
    {|type t = { who : string } let codec = Sift.greet
let now = Data.local "now" ~fallback:"…" (Data.Server_only.fn (fun () -> "secret"))
let view (p : t) = Fur.text (p.who ^ Data.value now)
let load conn = render { who = "secret" }|}

let%test "whatever page a handler gives, its components are asked for their data there" =
  let server = on_the_server Handler "web/handlers/greet.mlx" (payload ^ "let hello = Fun.id let load conn = render { who = conn }") in
  Hunt_unit.count_of server "Handler.respond conn" = 2

let%test "a load that the view uses is an error" =
  is_told ~that:"this is the server's alone" Handler "web/handlers/greet.mlx"
    {|type t = { who : string } let codec = Sift.greet let load conn = render { who = "secret" } let view (p : t) = Fur.text (load p.who)|}

let%test "of a form handler the browser gets the type of its payload" =
  handler
    {|type t = { email : string } let codec = Sift.form let key = "sk-secret" let view ctx = Fur.text key let submit _ (p : t) = page (Fur.text p.email)|}

let () = exit (Hunt_unit.run ())
