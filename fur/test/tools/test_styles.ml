open Fur_tools.Styles

let is css expected =
  let made = scoped ~scope:"x" css in
  let expected = String.concat "[data-fur=\"x\"]" (String.split_on_char '@' expected) in
  made = expected || (Printf.printf "%s\n  instead of\n%s\n" made expected; false)

let%test "each selector is for the scope, before a pseudo-element" =
  is ".a, .b > p { color: red }" ".a@, .b > p@ { color: red }"
  && is "details[open] > summary::after { top: 0 }" "details[open] > summary@::after { top: 0 }"
  && is "a:hover::before, a:before { top: 0 }" "a:hover@::before, a@:before { top: 0 }"

let%test "commas and colons in brackets and strings are no selector's end" =
  is ":is(.a, .b)[title='::,'] { color: red }" ":is(.a, .b)[title='::,']@ { color: red }"
  && is {|.a[title="}\""] { content: "{;}" }|} {|.a[title="}\""]@ { content: "{;}" }|}

let%test "rules in a condition are for the scope too, and so are those behind it" =
  scoped ~scope:"x" ".a { b: c }\n@media (max-width: 640px) { .b { d: e } }\n.f { g: h }"
  = ".a[data-fur=\"x\"] { b: c }\n@media (max-width: 640px) {\n.b[data-fur=\"x\"] { d: e }\n}\n.f[data-fur=\"x\"] { g: h }"

let%test "what has no selectors stays, and comments go" =
  scoped ~scope:"x" "/* a { brace */ @keyframes spin { from { rotate: 0 } to { rotate: 1turn } } @import 'a;b'; .s { a: b }"
  = "@keyframes spin { from { rotate: 0 } to { rotate: 1turn } }\n@import 'a;b';\n.s[data-fur=\"x\"] { a: b }"

let%test "a nested rule stays in its own" = is ".a { b: c; &:hover { d: e } }" ".a@ { b: c; &:hover { d: e } }"
let%test "what is not closed ends with the text" = List.for_all (fun css -> String.length (scoped ~scope:"x" css) >= 0) [ ".a { b: c"; ".a {"; ".a"; "/* x"; "'x"; ".a[ { }"; "\\" ]

let%test "an e-mail gets the rules of one class or one element" =
  inline ".a, p, .b .c, a:hover { color: red } @media print { .d { color: blue } } .e {}" = [ (".a", "color: red"); ("p", "color: red") ]

let%test "all styles of a file are of one scope, and each is known by its place" =
  let source = "let a = 1\n[%%style {css|.a { b: c }|css}]\n[%%style\n  {|.d { e: f }|}]\n" in
  List.map (fun (at, css) -> (css, String.sub source at (String.length css))) (in_source source) = [ (".a { b: c }", ".a { b: c }"); (".d { e: f }", ".d { e: f }") ]
  && in_source "[%%style \"no\"] [%%style {css| open" = []

let%test "the module of an app's styles" =
  Folder.having
    [ ("c/card.mlx", "let a = 1\n[%%style {css|.card { color: var(--ink, black); gap: var(--none, calc(1px + 2px)) }|css}]"); ("c/plain.mlx", "let a = 1");
      ("theme.css", "@layer theme { :root { --ink: var(--dark); --dark: #111; } }\n.x { --ink: red }") ]
  @@ fun folder ->
  let checked = ref [] and into = Filename.concat folder "styles.ml" in
  write ~check:(fun ~file css -> checked := (Filename.basename file, css) :: !checked) ~tokens:(Filename.concat folder "theme.css") ~into [ Filename.concat folder "c" ];
  let made = Folder.read folder "styles.ml" in
  let scope = scope [ ".card { color: var(--ink, black); gap: var(--none, calc(1px + 2px)) }" ] in
  Folder.has made (Printf.sprintf ".card[data-fur=%S] { color: var(--ink, black)" scope)
  && Folder.has made (Printf.sprintf "(%S, \".card\", \"color: #111; gap: var(--none, calc(1px + 2px))\");" scope)
  && match !checked with [ ("card.mlx", css) ] -> String.starts_with ~prefix:"         \n" css && Folder.has css "\n              .card {" | _ -> false
