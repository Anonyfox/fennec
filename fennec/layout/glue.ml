module Routes = Fur_tools.Routes

open Facts

let made = "(* Made of the files of the app. *)\n"
let lines = String.concat ""

let shared side model =
  (* the browser's side has no Fennec and no Paw *)
  let is_there (name, _) = side = On_the_server || not (List.mem name [ "Fennec"; "Paw" ]) in
  made ^ lines (List.map (fun (name, what) -> Printf.sprintf "module %s = %s\n" name what) (List.filter is_there (Model.covered model)))

let paths (model : Model.t) =
  let path (app : Model.app) (page : Model.page) =
    let holes = List.filter_map (function Routes.Literal _ -> None | Param p -> Some (p, Routes.name [ Param p ]) | Rest r -> Some ("*", Routes.name [ Rest r ])) page.segments in
    Printf.sprintf "  let %s %s = Fur.Router.at %S %S [%s]\n" (Routes.name page.segments)
      (if holes = [] then "()" else String.concat " " (List.map (fun (_, hole) -> "~" ^ hole) holes))
      app.base (Routes.pattern page.segments)
      (String.concat "; " (List.map (fun (hole, value) -> Printf.sprintf "(%S, %s)" hole value) holes))
  in
  let app (app : Model.app) = Printf.sprintf "module %s = struct\n%send\n" (String.capitalize_ascii app.name) (lines (List.map (path app) app.pages)) in
  made ^ lines (List.map app model.apps)

let absolute (app : Model.app) (page : Model.page) =
  match Routes.pattern page.segments with "/" when app.base <> "" -> app.base | pattern -> app.base ^ pattern

(* an app as both sides have it. What the server answers by itself is named too, so that no pattern behind it takes it. *)
let mount ~document (app : Model.app) =
  let whole = String.capitalize_ascii app.name in
  let page (page : Model.page) =
    let pattern = Routes.pattern page.segments in
    if page.kind = Seen then Printf.sprintf "\n      |> Fur.Router.page %S %s.make" pattern (Model.module_ app page) else Printf.sprintf "\n      |> Fur.Router.elsewhere %S" pattern
  in
  Printf.sprintf "{ Fur.Mount.base = %S; root = %s.Layout.make; app = %S; static = %b; document = %s;\n    router = Fur.Router.make ~base:%S%s ()%s }" app.base whole app.name
    app.static document app.base
    (if app.not_found then " ~not_found:" ^ whole ^ ".Not_found.make" else "")
    (lines (List.map page app.pages))

let drawn (model : Model.t) = List.filter (fun (app : Model.app) -> app.drawn) model.apps

let styled (model : Model.t) (app : Model.app) = model.theme || app.style

let frames (model : Model.t) =
  let app (app : Model.app) =
    let file name = Printf.sprintf "%S" (Printf.sprintf "/_apps/%s/%s" app.name name) in
    Printf.sprintf "let %s ctx = Fennec.Document.around ~icons:[%s]%s%s ctx\n" app.name
      (String.concat "; " (List.map (Printf.sprintf "%S") model.icons))
      (if styled model app then " ~sheet:" ^ file "main.css" else "")
      (if app.script <> None then " ~script:" ^ file "vendor.js" else "")
  in
  made ^ lines (List.map app (drawn model))

let routes (model : Model.t) =
  let app (app : Model.app) =
    let page (page : Model.page) =
      Printf.sprintf "\n      (%S, %s)" (absolute app page) 
        (match page.kind with
        | Seen -> "Drawn"
        | Loaded | Submitted -> "Page " ^ Model.module_ app page ^ ".serve"
        | Answered -> "Address " ^ Model.module_ app page ^ ".serve")
    in
    Printf.sprintf "let %s =\n  { Fennec.Web_app.styles = Styles.css; pages = [%s ];\n    mount = %s }\n" app.name
      (String.concat ";" (List.map page app.pages))
      (if app.drawn then "Some " ^ mount ~document:("Frames." ^ app.name) app else "None")
  in
  made ^ lines (List.map app model.apps)

let style ~to_web (model : Model.t) (app : Model.app) =
  (* a component's style is in no layer, so it wins over the frame, and that over the theme *)
  "@layer theme, app;\n"
  ^ (if model.theme then Printf.sprintf "@import url(\"%s/theme.css\") layer(theme);\n" to_web else "")
  ^ if app.style then Printf.sprintf "@import url(\"%s/apps/%s/style.css\") layer(app);\n" to_web app.name else ""

let program ~name ~libraries text =
  Printf.sprintf
    "(rule\n (target %s.ml)\n (action (with-stdout-to %s.ml (echo %S))))\n\
     (executable\n (name %s)\n (modules %s)\n (modes js)\n (libraries %s)\n (flags (:standard -w -a)))\n"
    name name text name name (String.concat " " libraries)

let bundles (model : Model.t) =
  let live = [ "app"; "pages"; "fur.client"; "fennec.pulse.live.client.browser" ] in
  let app (app : Model.app) =
    let name = app.name in
    let script =
      if app.static then []
      else [ program ~name ~libraries:live (Printf.sprintf "open Pages\nlet () = Fur_csr.start [ %s ]\n" (mount ~document:"(fun _ -> Fur.text \"\")" app)) ]
    and style =
      if not (styled model app) then []
      else
        [ Printf.sprintf
            "(rule\n (target %s.css)\n (deps (glob_files_rec ../../web/*.css) (glob_files_rec ../../web/*.scss))\n (action (progn\n\
            \  (with-stdout-to %s.sheet.css (echo %S))\n  (run %%{bin:fennec} build --out-name %s.css -o . %s.sheet.css))))\n"
            name name (style ~to_web:"../../web" model app) name name ]
    and by_hand =
      match app.script with
      | None -> []
      | Some file ->
        [ Printf.sprintf
            "(rule\n (target %s.vendor.js)\n (deps (glob_files_rec ../../web/apps/%s/*.ts) (glob_files_rec ../../web/apps/%s/*.js))\n\
            \ (action (run %%{bin:fennec} build --format iife --out-name %s.vendor.js -o . ../../web/apps/%s/%s)))\n"
            name name name name name file ]
    and of_pages =
      List.filter_map
        (fun (page : Model.page) ->
          if page.kind <> Loaded then None
          else Some (program ~name:(Model.name app.name page.file) ~libraries:live (Printf.sprintf "let () = Pages.%s.boot ()\n" (Model.module_ app page))))
        app.pages
    in
    script @ style @ by_hand @ of_pages
  in
  let islands =
    if model.islands = [] then [] else [ program ~name:"fur_islands" ~libraries:[ "app"; "fur.client" ] (Fur_tools.Islands.boot model.islands) ]
  in
  lines (List.concat_map app (drawn model) @ islands)

let%fixture shop files =
  Hunt_unit.with_files
    ([ ("web/apps/shop/layout.mlx", "let base = \"/s\""); ("web/apps/shop/index.mlx", ""); ("web/apps/shop/new.mlx", ""); ("web/apps/shop/products/id_.mlx", "");
       ("web/apps/shop/not_found.mlx", ""); ("web/apps/shop/feed_xml.ml", ""); ("web/apps/shop/order.mlx", "let load conn = ()"); ("web/apps/shop/join.mlx", "let submit conn t = ()"); ("collections/order.ml", "") ]
    @ files)
    Model.read

let%test "the server's routes: what is seen is in the router, what answers by itself is served, what is not there has its page" =
  let routes = routes (shop []) in
  List.for_all (Hunt_unit.contains routes)
    [ "let shop ="; "Fur.Router.make ~base:\"/s\" ~not_found:Shop.Not_found.make ()"; "|> Fur.Router.page \"/products/:id\" Shop.Products.Id_.make";
      "(\"/s\", Drawn)"; "(\"/s/order\", Page Shop.Order.serve)"; "(\"/s/join\", Page Shop.Join.serve)"; "(\"/s/feed.xml\", Address Shop.Feed_xml.serve)"; "|> Fur.Router.elsewhere \"/order\""; "document = Frames.shop" ]
  && not (Hunt_unit.contains routes "Fur.Router.page \"/order\"")

let%test "an app that only machines use is its addresses, without a frame, a script or a sheet" =
  let model = Hunt_unit.with_files [ ("web/apps/api/v1/orders/id_.ml", ""); ("web/theme.css", "") ] Model.read in
  Hunt_unit.contains (routes model) "(\"/v1/orders/:id\", Address Api.V1.Orders.Id_.serve) ];\n    mount = None }"
  && frames model = made && bundles model = ""

let%test "the frame of an app knows what there is for it" =
  let frames files = frames (shop files) in
  Hunt_unit.contains (frames [ ("public/favicon.svg", ""); ("web/theme.css", "") ]) "let shop ctx = Fennec.Document.around ~icons:[\"favicon.svg\"] ~sheet:\"/_apps/shop/main.css\" ctx\n"
  && Hunt_unit.contains (frames [ ("web/apps/shop/script.ts", "") ]) "around ~icons:[] ~script:\"/_apps/shop/vendor.js\" ctx"

let%test "an address is a function, with the base of its app" =
  let paths = paths (shop []) in
  List.for_all (Hunt_unit.contains paths)
    [ "module Shop = struct\n"; "let root () = Fur.Router.at \"/s\" \"/\" []\n"; "let new_ () ="; "let products_id ~id = Fur.Router.at \"/s\" \"/products/:id\" [(\"id\", id)]\n" ]

let%test "a page finds what it covers, and in the browser only what is there" =
  let model = shop [ ("web/apps/shop/fennec.mlx", "") ] in
  shared On_the_server model = made ^ "module Fennec = Fennec\nmodule Order = Order\n" && shared In_the_browser model = made ^ "module Order = Order\n"

let%test "each app has its script and its sheet; a static one no script, a page with a load its own" =
  let live = bundles (shop [ ("web/theme.css", ""); ("web/apps/shop/style.css", "") ]) and still = bundles (Hunt_unit.with_files [ ("web/apps/press/layout.mlx", "let static = true") ] Model.read) in
  List.for_all (Hunt_unit.contains live) [ "(name shop)"; "Fur_csr.start"; "(name shop__order)"; "Pages.Shop.Order.boot ()"; "theme.css"; "apps/shop/style.css" ]
  && (not (Hunt_unit.contains live "shop__join")) && still = ""
