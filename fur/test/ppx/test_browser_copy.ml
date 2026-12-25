(* What the browser gets of a component that has a part for the server: never the word "secret", and all that its own part
   needs. *)

open Ppxlib

let contains = Hunt_unit.contains
let is_refused text = String.starts_with ~prefix:"Error: fur: " text

let side ~browser path text =
  let source = Lexing.from_string text in
  Lexing.set_filename source path;
  match Fur_ppx_rules.component ?for_the_browser:(if browser then Some [] else None) (Parse.implementation source) with
  | copy -> Pprintast.string_of_structure copy
  | exception exn -> ( match Location.Error.of_exn exn with Some e -> "Error: " ^ Location.Error.message e | None -> raise exn)

(* [keeps] stands in the browser's copy; no secret does; the server has all of it *)
let is_clean ?(keeps = []) path text =
  let browser = side ~browser:true path text and server = side ~browser:false path text in
  let wrong =
    (if contains browser "secret" then [ "has a secret" ] else [])
    @ (if is_refused browser || is_refused server then [ "is refused" ] else [])
    @ (if contains server "secret" then [] else [ "is without its secret on the server" ])
    @ List.filter_map (fun part -> if contains browser part then None else Some ("lacks " ^ part)) keeps
  in
  if wrong <> [] then Printf.eprintf "%s\n  %s\nthe browser gets:\n%s\n" text (String.concat ", " wrong) browser;
  wrong = []

(* the browser's copy is not made at all, and the message says [that] *)
let is_told ~that path text =
  let browser = side ~browser:true path text in
  let told = is_refused browser && contains browser that in
  if not told then Printf.eprintf "%s\nthe browser gets:\n%s\n" text browser;
  told

(* ---- a component with a Data.local ---- *)

let component ?keeps text = is_clean ?keeps "web/components/weather.mlx" text
let component_is_told = is_told "web/components/weather.mlx"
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
  let browser = side ~browser:true "web/components/plain.mlx" text in
  browser = side ~browser:false "web/components/plain.mlx" text && contains browser "longest = 500"

let%test "what another file may use stays, and what is gone says so" =
  let browser =
    side ~browser:true "web/components/weather.mlx"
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

(* ---- an app's document shell ---- *)

let%test "the document shell of an app stays on the server" =
  is_clean ~keeps:[ {|let base = "/shop"|}; "let template _ = Fur.raw" ] "web/apps/shop/main.mlx"
    {|let base = "/shop" module Shell = struct let make _ = Fur.text "secret" end let template = Shell.make|}

let () = exit (Hunt_unit.run ())
