open Fur_tools.Routes

let app files f = Folder.having (List.map (fun file -> (file, "")) files) f
let routes files = app files (fun app -> List.map (fun page -> (pattern page.segments, page.file)) (pages app))
let refused files = match routes files with _ -> "" | exception Failure why -> why

let%test "a file is its path" =
  routes [ "index.mlx"; "about.mlx"; "docs/index.mlx"; "docs/intro.mlx"; "main.mlx"; "layout.mlx"; "notes.md" ]
  = [ ("/", "index.mlx"); ("/about", "about.mlx"); ("/docs", "docs/index.mlx"); ("/docs/intro", "docs/intro.mlx") ]

let%test "a name is asked before a parameter, and that before a rest" =
  routes [ "products/id_.mlx"; "products/new.mlx"; "docs/rest__.mlx"; "docs/api/rest__.mlx"; "docs/intro.mlx"; "lang_/rest__.mlx" ]
  = [ ("/docs/intro", "docs/intro.mlx"); ("/products/new", "products/new.mlx"); ("/docs/api/*", "docs/api/rest__.mlx");
      ("/products/:id", "products/id_.mlx"); ("/docs/*", "docs/rest__.mlx"); ("/:lang/*", "lang_/rest__.mlx") ]

let%test "two pages of one path are refused, and so is a page behind a rest" =
  refused [ "docs.mlx"; "docs/index.mlx" ] = "docs/index.mlx and docs.mlx have the same path. Keep one of them."
  && refused [ "id_.mlx"; "slug_.mlx" ] = "id_.mlx and slug_.mlx have the same path. Keep one of them."
  && refused [ "a_b.mlx"; "a/b.mlx" ] = "a/b.mlx and a_b.mlx have the same name in Paths. Keep one of them."
  && Folder.has (refused [ "rest__/x.mlx" ]) "nothing can follow a rest"

let%test "what is written for an app" =
  Folder.having
    [ ("shop/main.mlx", "let base = \"\"\nlet static = true\n"); ("shop/layout.mlx", ""); ("shop/index.mlx", ""); ("shop/new.mlx", "");
      ("shop/products/id_.mlx", ""); ("shop/docs/rest__.mlx", ""); ("shop/rest__.mlx", "") ]
  @@ fun folder ->
  let app = Filename.concat folder "shop" in
  write ~app ~into:app;
  let routes = Folder.read app "routes.ml" and paths = Folder.read app "paths.ml" in
  Folder.has routes "Router.make ~base ~not_found:Rest__.make ()" && Folder.has routes "|> Router.page \"/products/:id\" Products.Id_.make"
  && Folder.has routes "app = \"shop\"; static = true"
  && (not (Folder.has routes "Router.page \"/*\""))
  && Folder.has paths "let root () = Router.at Main.base \"/\" []\n" && Folder.has paths "let new_ () = "
  && Folder.has paths "let products_id ~id = Router.at Main.base \"/products/:id\" [(\"id\", id)]\n"
  && Folder.has paths "let docs_rest ~rest = Router.at Main.base \"/docs/*\" [(\"*\", rest)]\n"

let%test "an app is static only by a line of its own" =
  let static main = Folder.having [ ("main.mlx", main) ] is_static in
  static "let base = \"\"\nlet static = true" && (not (static "let base = \"\"")) && not (static "let f () =\n  let static = true in ()")
