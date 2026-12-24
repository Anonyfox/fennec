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

(* ---- a component with a Data.local ---- *)

let component ?keeps text = is_clean ?keeps Component "web/components/weather.mlx" text
let component_is_told = is_told Component "web/components/weather.mlx"
let with_view text = text ^ "\nlet view = Fur.text (Data.value now)"

let%test "a fetcher stays on the server, however the call is written" =
  let fetch = {|Data.Server_only.fn (fun () -> "sk-secret")|} in
  List.for_all
    (fun text -> component ~keeps:[ {|local_client "weather" ~fallback:|} ] (with_view text))
    [
      {|let now = Data.local "weather" ~fallback:"…" (|} ^ fetch ^ ")";
      {|let now = Data.local "weather" ~fallback:"…" @@ |} ^ fetch;
      {|let now = Data.local "weather" ~fallback:"…" @@ Data.Server_only.fn @@ fun () -> "sk-secret"|};
      {|let now = |} ^ fetch ^ {| |> Data.local "weather" ~fallback:"…"|};
      {|let now = (Data.local "weather" ~fallback:"…") (|} ^ fetch ^ ")";
      {|let now = Data.local "weather" ~fallback:"…" (|} ^ fetch ^ " : string Data.Server_only.t)";
      {|let now = Data.local "weather" ~fallback:"…" (if dev then stub else |} ^ fetch ^ ")";
      "let fetch = " ^ fetch ^ {| let now = Data.local "weather" ~fallback:"…" fetch|};
      "module Only = Data.Server_only let now = Data.local \"weather\" ~fallback:\"…\" (Only.fn (fun () -> \"sk-secret\"))";
      "open Data let now = local \"weather\" ~fallback:\"…\" (Server_only.fn (fun () -> \"sk-secret\"))";
    ]
  && component ~keeps:[ {|local_client "weather"|} ] (with_view ({|let now = Data.local "weather" (|} ^ fetch ^ {|) ~fallback:"…"|}))
  && component ~keeps:[ {|model_local_client Now.codec "weather"|} ]
       (with_view ({|let now = Data.model_local Now.codec "weather" ~fallback:Now.none (|} ^ fetch ^ ")"))

let%test "what only the fetcher uses stays on the server with it, and what the view uses does not" =
  component ~keeps:[ "let degrees t"; "let unit_" ]
    (with_view
       {|let key = "sk-secret"
let unit_ = "°"
let degrees t = string_of_int t ^ unit_
module Api = struct let pepper = "pepper-secret" let ask k = pepper ^ k end
let rec retry n = if n = 0 then "secret" else retry (n - 1)
let ask () = Api.ask (retry 3 ^ key)
let now = Data.local "weather" ~fallback:(degrees 0) (Data.Server_only.fn (fun () -> degrees (ask ())))|})

let%test "a name that the view binds itself is not the one of the fetcher" =
  component ~keeps:[ "shout key"; "label ~key" ]
    (with_view
       {|let key = "sk-secret"
let row = "row-secret"
let label ~key () = key ^ (match key with row -> row) ^ { row = "" }.row
let shout = fun key -> let row = key in String.uppercase_ascii row
let now = Data.local "weather" ~fallback:"…" (Data.Server_only.fn (fun () -> ask key row))|})

let%test "an element is not the value of its name" =
  component ~keeps:[ "let text" ]
    {|let code = "code-secret" let text = "shown"
let now = Data.local "weather" ~fallback:"…" (Data.Server_only.fn (fun () -> ask code))
let view = (code ~children:[ Fur.text text; Fur.text (Data.value now) ] () [@JSX])|}

let%test "a let inside of the component that only the fetcher uses stays on the server" =
  component ~keeps:[ "let city = "; "local_client" ]
    {|let make ~id () =
  let key = "sk-secret" in
  let module Api = struct let pepper = "pepper-secret" end in
  let city = "city " ^ id in
  let sign text = key ^ Api.pepper ^ text in
  let now = Data.local ("weather-" ^ id) ~fallback:"…" (Data.Server_only.fn (fun () -> ask (sign city))) in
  Fur.text (city ^ Data.value now)|}

let%test "of a module that both use the browser gets what it names" =
  component ~keeps:[ "let degrees t"; "module Weather" ]
    (with_view
       {|module Weather = struct
  let key = "sk-secret"
  let sign = "sign-secret" ^ key
  let degrees t = string_of_int t ^ "°"
end
let now = Data.local "weather" ~fallback:(Weather.degrees 0) (Data.Server_only.fn (fun () -> Weather.sign))|})

let%test "a component without a fetcher is copied as it is" =
  let text = {|let longest = 500 let () = print_string "both" let view = Fur.text "hello"|} in
  let browser = in_the_browser Component "web/components/plain.mlx" text in
  browser = on_the_server Component "web/components/plain.mlx" text && contains browser "longest = 500"

let%test "what another file may use stays, and what is gone says so" =
  let browser =
    in_the_browser Component "web/components/weather.mlx"
      {|let key = "sk-secret" let title = "Weather"
let now = Data.local "weather" ~fallback:"…" (Data.Server_only.fn (fun () -> ask key))
let make () = Fur.text (Data.value now)|}
  in
  contains browser {|let title = "Weather"|} && contains browser "let key = Only_on_the_server" && contains browser "type only_on_the_server"

let%test "a fetcher that cannot be told apart is an error" =
  List.for_all
    (fun text -> component_is_told ~that:"this would take the server's code to the browser" (with_view text))
    [
      {|let data = Data.local "weather" ~fallback:"…" let now = data (Data.Server_only.fn (fun () -> "sk-secret"))|};
      {|let local = Data.local let now = local "weather" (Data.Server_only.fn (fun () -> "sk-secret"))|} ^ {| ~fallback:"…"|} ^ " let f = Data.Server_only.fn";
      {|module D = Data let fetch = D.Server_only.fn (fun () -> "sk-secret") let now = D.local "weather" ~fallback:"…" fetch|};
    ]

let%test "a fetcher that its caller brings is an error, since the caller's copy has it" =
  List.for_all
    (component_is_told ~that:"its body stands where this is called")
    [
      {|let data name fetch = Data.local name ~fallback:"…" (Data.Server_only.fn fetch)|};
      {|let data name fetch = Data.local name ~fallback:"…" (Data.Server_only.fn (fun () -> String.trim (fetch ())))|};
      {|let data name fetch = Data.local name ~fallback:"…" fetch|};
      {|let data name api = Data.local name ~fallback:"…" (Data.Server_only.fn (fun () -> api.fetch name))|};
    ]
  && component ~keeps:[ "local_client" ]
       {|let make ~id () = let now = Data.local id ~fallback:"…" (Data.Server_only.fn (fun () -> ask "sk-secret" id)) in Fur.text (Data.value now)|}

let%test "a name behind an open that the server's part uses too is an error, and one that it does not is no question" =
  let text view = {|let key = "sk-secret" let small = 1
let now = Data.local "weather" ~fallback:"…" (Data.Server_only.fn (fun () -> ask key))
let view = |} ^ view in
  component_is_told ~that:"uses `key`, and here, after an `open` or in `M.( … )`" (text "Note.(label key)")
  && component_is_told ~that:"uses `key`" (text "let open Note in label key")
  && component ~keeps:[ "let small = 1" ] (text "Note.(label small)")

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

(* ---- an app's document shell ---- *)

let%test "the document shell of an app stays on the server" =
  is_clean ~keeps:[ {|let base = "/shop"|}; "let template _ = Fur.raw" ] Component "web/apps/shop/main.mlx"
    {|let base = "/shop" module Shell = struct let make _ = Fur.text "secret" end let template = Shell.make|}

let () = exit (Hunt_unit.run ())
