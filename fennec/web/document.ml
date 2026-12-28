open Fur

let icon name =
  let link rel more = h "link" ([ attr "rel" rel; attr "href" ("/" ^ name) ] @ List.map (fun (name, value) -> attr name value) more) [] in
  match Filename.extension name with
  | ".svg" -> link "icon" [ ("type", "image/svg+xml") ]
  | ".ico" -> link "icon" [ ("sizes", "any") ]
  | _ -> link "apple-touch-icon" []

(* A page that stays as the server drew it has no element for a script to take over. *)
let body (ctx : Doc.ctx) =
  if ctx.script = "" || ctx.script = Island.script then Doc.outlet ctx else h "div" [ attr "id" "app" ] [ Doc.outlet ctx ]

module Translations = Fennec_translations

let alternate (lang, href) = h "link" [ attr "rel" "alternate"; attr "hreflang" lang; attr "href" href ] []

(* The first language is the one that somebody gets whose own is not there, and "x-default" says so *)
let in_languages = function [] -> [] | (_, first) :: _ as several -> List.map alternate (several @ [ ("x-default", first) ])

let%test "a page says where it is in other languages, and where for everybody else" =
  in_languages [] = []
  && String.concat "" (List.map to_html (in_languages [ ("en", "/en"); ("de", "/de") ]))
     = {|<link rel="alternate" hreflang="en" href="/en"/><link rel="alternate" hreflang="de" href="/de"/><link rel="alternate" hreflang="x-default" href="/en"/>|}

(* The site has one address, and the program hears another one behind a proxy. A page that says its canonical address has said it *)
let origin tags =
  let of_address address =
    match String.split_on_char '/' address with (("http:" | "https:") as scheme) :: "" :: host :: _ when host <> "" -> Some (scheme ^ "//" ^ host) | _ -> None
  in
  let said = function Head.Link attrs when List.assoc_opt "rel" attrs = Some "canonical" -> Option.bind (List.assoc_opt "href" attrs) of_address | _ -> None in
  List.find_map said tags

let%test "the origin of a site is that of the canonical address" =
  let of_ href = origin [ Head.Tag.title "Den"; Head.Tag.link ~rel:"icon" "https://cdn.example/a.svg"; Head.Tag.link ~rel:"canonical" href ] in
  of_ "https://den.example/en/dens" = Some "https://den.example" && of_ "https://den.example" = Some "https://den.example" && of_ "/en/dens" = None && origin [] = None

(* for whoever looks for the same page in a language of their own, and for the menu of them in a page that is live *)
let alternates () =
  match Paw.Conn.current () with None -> [] | Some conn -> in_languages (Translations.alternates ?origin:(origin Head.(resolve (peek (sources ())))) conn)

let langs () = match Fennec_texts.all () with [ _ ] -> [] | several -> [ attr "data-langs" (String.concat " " several) ]

(* before the script that says it *)
let texts (ctx : Doc.ctx) =
  let lang = Fennec_texts.lang () in
  if ctx.script <> "" && Translations.has_texts lang then [ h "script" [ attr "src" (Filename.dirname ctx.script ^ "/" ^ lang ^ ".js"); attr "defer" "" ] [] ] else []

let around ?(icons = []) ?sheet ?script ctx =
  let there what f = match what with Some what -> [ f what ] | None -> [] in
  h "html"
    (attr "lang" (Doc.lang ~default:(Fennec_texts.lang ()) ctx) :: langs ())
    [ h "head" []
        ([ h "meta" [ attr "charset" "utf-8" ] []; h "meta" [ attr "name" "viewport"; attr "content" "width=device-width, initial-scale=1" ] [] ]
        @ List.map icon icons
        @ [ Doc.head ctx ]
        @ alternates ()
        @ there sheet (fun href -> h "link" [ attr "rel" "stylesheet"; attr "href" href ] [])
        (* behind the sheet, so what a component says of itself wins *)
        @ (if ctx.styles = "" then [] else [ h "style" [] [ Doc.styles ctx ] ])
        @ there script (fun src -> h "script" [ attr "src" src; attr "defer" "" ] []));
      h "body" [] ((body ctx :: texts ctx) @ [ Doc.scripts ctx ]) ]

let%test "a page stands in what every document needs, and nothing is there that the app does not have" =
  let ctx = Data.with_context (fun () -> Head.lang "de"; Head.title "Bau"; Doc.around ~styles:".a{}" ~script:"/_apps/den/main.js" "<p>hi</p>") in
  let full = to_html (around ~icons:[ "favicon.svg"; "apple-touch-icon.png" ] ~sheet:"/_apps/den/main.css" ctx) in
  let bare = to_html (around (Data.with_context (fun () -> Doc.around "<p>hi</p>"))) in
  List.for_all (Hunt_unit.contains full)
    [ {|<html lang="de">|}; ">Bau</title>"; {|<link rel="icon" href="/favicon.svg" type="image/svg+xml"/>|}; {|<link rel="apple-touch-icon" href="/apple-touch-icon.png"/>|};
      {|<link rel="stylesheet" href="/_apps/den/main.css"/><style>.a{}</style></head>|}; {|<div id="app"><p>hi</p></div>|}; {|src="/_apps/den/main.js"|} ]
  && bare
     = {|<html lang="en"><head><meta charset="utf-8"/><meta name="viewport" content="width=device-width, initial-scale=1"/></head><body><p>hi</p></body></html>|}
