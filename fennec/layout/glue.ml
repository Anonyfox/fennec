module Routes = Fur_tools.Routes

open Facts

let made = "(* Made of the files of the app. *)\n"
let lines = String.concat ""

let shared side model =
  (* the browser's side has no Fennec and no Paw *)
  let is_there (name, _) = side = On_the_server || not (List.mem name [ "Fennec"; "Paw" ]) in
  made ^ lines (List.map (fun (name, what) -> Printf.sprintf "module %s = %s\n" name what) (List.filter is_there (Model.covered model)))

(* There can be a thousand of them, and all are compiled again with each new page. So the ones without a part that changes are written as what the compiler has least to do with, by something that no page can be called. *)
let paths (model : Model.t) =
  let path { name; base; pattern; holes; _ } =
    if holes = [] then Printf.sprintf "  let %s = %S ^/ %S\n" name base pattern
    else
      Printf.sprintf "  let %s %s = Fur.Router.at %S %S [%s]\n" name
        (String.concat " " (List.map (fun (_, hole) -> "~" ^ hole) holes))
        base pattern
        (String.concat "; " (List.map (fun (hole, value) -> Printf.sprintf "(%S, %s)" hole value) holes))
  in
  let all = addresses model in
  let app (app : Model.app) =
    let name = String.capitalize_ascii app.name in
    Printf.sprintf "module %s = struct\n%send\n" name (lines (List.map path (List.filter (fun (address : address) -> address.app = name) all)))
  in
  made ^ "let ( ^/ ) base pattern () = Fur.Router.at base pattern []\n" ^ lines (List.map app model.apps)

let absolute (app : Model.app) (page : Model.page) =
  match Routes.pattern page.segments with "/" when app.base <> "" -> app.base | pattern -> app.base ^ pattern

(* the layouts of a page as {!Fur.Router.page} has them, from the outside in *)
let within app (page : Model.page) =
  "[" ^ String.concat "; " (List.map (fun (layout : Model.layout) -> Printf.sprintf "(%S, %s.make)" layout.part (Model.module_ app layout.within)) page.layouts) ^ "]"

(* an app as both sides have it. What the server answers by itself is named too, so that no pattern behind it takes it. *)
(* the parameter of an address that says the language, as the folder [lang_/] makes it *)
let lang = "lang"

(* an app whose pages all say their language in the address, so that its beginning has none *)
let begins_with_a_language (model : Model.t) (app : Model.app) =
  let there segments = List.exists (fun (page : Model.page) -> page.segments = segments) app.pages in
  model.langs <> [] && there [ Routes.Param lang ] && not (there [])

let mount ~document (model : Model.t) (app : Model.app) =
  let whole = String.capitalize_ascii app.name in
  let page (page : Model.page) =
    let pattern = Routes.pattern page.segments in
    (* a click in a live app goes to the next page without the server; one that says itself who may open it has the server asked *)
    let apart = if page.asks && not app.static then " ~apart:true" else "" in
    let asked =
      match List.find_opt (fun (layout : Model.layout) -> layout.asks) (List.rev page.layouts) with
      | Some layout when not app.static -> Printf.sprintf " ~asked:%S" layout.part
      | _ -> ""
    in
    let within = if page.layouts = [] then "" else " ~within:" ^ within app page in
    if page.kind = Seen then Printf.sprintf "\n      |> Fur.Router.page%s%s%s %S %s.make" apart within asked pattern (Model.module_ app page.file) else Printf.sprintf "\n      |> Fur.Router.elsewhere %S" pattern
  in
  Printf.sprintf "{ Fur.Mount.base = %S; root = %s.Layout.make; app = %S; static = %b; document = %s;\n    router = Fur.Router.make ~base:%S%s%s ()%s }" app.base whole app.name
    app.static document app.base
    (if model.langs = [] then "" else Printf.sprintf " ~fixed:[%S]" lang)
    (if app.not_found then " ~not_found:" ^ whole ^ ".Not_found.make" else "")
    ((if begins_with_a_language model app then "\n      |> Fur.Router.elsewhere \"/\"" else "") ^ lines (List.map page app.pages))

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

(* Where each page is, by the name of its file: what it is there, it says itself ({!Fennec.Of_files}). So this is compiled without any of them. *)
let routes (model : Model.t) =
  let file (app : Model.app) file = app.name ^ "/" ^ Filename.remove_extension file in
  let app (app : Model.app) =
    let page (page : Model.page) =
      let below (layout : Model.layout) = Printf.sprintf "Below (%S, %S)" layout.part (file app layout.within) in
      (* a click in a live app goes to the next page without the server; one that says itself who may open it has the server asked *)
      let asked = List.find_opt (fun (layout : Model.layout) -> layout.asks) (List.rev page.layouts) in
      let of_live = if app.static then [] else (match asked with Some layout -> [ Printf.sprintf "Asked %S" layout.part ] | None -> []) @ if page.asks then [ "Apart" ] else [] in
      Printf.sprintf "\n  (%S, %S, [%s])" (Routes.pattern page.segments) (file app page.file) (String.concat "; " (List.map below page.layouts @ if page.kind = Seen then of_live else []))
    in
    let login = List.find_opt (fun page -> Routes.pattern page.Model.segments = "/login") (List.filter (fun page -> page.Model.kind <> Answered) app.pages) in
    let login = match login with Some page -> Some (absolute app page) | None -> if app.base = "/login" then Some app.base else None in
    let served = List.map (fun name -> Printf.sprintf "%S" ("/_apps/" ^ name)) in
    let script name = (name ^ "/main.js") :: List.map (fun lang -> Printf.sprintf "%s/%s.js" name lang) model.langs in
    let files =
      if not app.drawn then []
      else
        (if app.static then [] else script app.name)
        @ (if styled model app then [ app.name ^ "/main.css" ] else [])
        @ (if app.script <> None then [ app.name ^ "/vendor.js" ] else [])
        @ List.concat_map (fun (page : Model.page) -> if page.kind = Live then script (Model.name app.name page.file) else []) app.pages
        @ if model.islands <> [] then script "fur_islands" else []
    in
    let live = app.drawn && (model.islands <> [] || (not app.static) || List.exists (fun (page : Model.page) -> page.kind = Live) app.pages) in
    let when_ is word = if is then " " ^ word else "" in
    Printf.sprintf "let %s = Fennec.Of_files.app%s%s%s%s%s%s ~styles:Styles.css ~files:[%s] ~base:%S %S [%s ]\n" app.name
      (when_ app.drawn ("~document:Frames." ^ app.name))
      (when_ app.static "~static:true") (when_ live "~live:true")
      (when_ (model.langs <> []) "~langs:true")
      (when_ (begins_with_a_language model app) "~to_its_language:true")
      (match login with Some path -> Printf.sprintf " ~login:%S" path | None -> "")
      (String.concat "; " (served files))
      app.base app.name
      (String.concat ";" (List.map page app.pages))
  in
  made ^ lines (List.map app model.apps)
  ^ Printf.sprintf "let () = Fennec.Web_app.there_are [%s]\n" (String.concat "; " (List.map (fun (app : Model.app) -> Printf.sprintf "%S" app.name) model.apps))
  ^ "let () = Fennec.Web_root.embed Assets.lookup\n"

(* What it is from outside changes with an app and not with a page, so [server.ml] is not compiled again for each new page. *)
let routes_interface (model : Model.t) = made ^ lines (List.map (fun (app : Model.app) -> Printf.sprintf "val %s : Fennec.Web_app.t\n" app.name) model.apps)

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

(* What a page has to say in each language stands beside its script. A release has read that script and leaves out what is not in it; while
   somebody works on the app that would only be one more thing to wait for. *)
let texts (model : Model.t) name =
  if model.langs = [] then ""
  else
    let rule condition script =
      Printf.sprintf "(rule\n (targets %s)\n (enabled_if (%s %%{profile} release))\n (deps (glob_files ../../texts/*.po)%s)\n (action (run %%{bin:fennec} app-files page-texts %s ../../texts%s)))\n"
        (String.concat " " (List.map (fun lang -> Printf.sprintf "%s.%s.texts.js" name lang) model.langs))
        condition
        (if script then Printf.sprintf " %s.bc.js" name else "")
        name
        (if script then Printf.sprintf " %s.bc.js" name else "")
    in
    rule "=" true ^ rule "<>" false

let of_app model (app : Model.app) = Printf.sprintf "open Pages\nlet () = Fur_csr.start [ %s ]\n" (mount ~document:"(fun _ -> Fur.text \"\")" model app)
let of_page (app : Model.app) (page : Model.page) = Printf.sprintf "let () = Pages.%s.boot ~base:%S\n" (Model.module_ app page.file) app.base
let live_pages (app : Model.app) = List.filter (fun (page : Model.page) -> page.kind = Live) app.pages

let entries (model : Model.t) =
  let one (app : Model.app) = (if app.static then [] else [ (app.name, of_app model app) ]) @ List.map (fun (page : Model.page) -> (Model.name app.name page.file, of_page app page)) (live_pages app) in
  List.concat_map one (drawn model) @ if model.islands = [] then [] else [ ("fur_islands", Fur_tools.Islands.boot model.islands) ]

let bundles (model : Model.t) =
  let program ~name ~libraries text = program ~name ~libraries text ^ texts model name in
  let live = [ "app"; "pages"; "fur.client"; "fennec.pulse.live.client.browser" ] in
  let app (app : Model.app) =
    let name = app.name in
    let script =
      if app.static then []
      else [ program ~name ~libraries:live (of_app model app) ]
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
    and of_pages = List.map (fun (page : Model.page) -> program ~name:(Model.name app.name page.file) ~libraries:live (of_page app page)) (live_pages app) in
    script @ style @ by_hand @ of_pages
  in
  let islands =
    if model.islands = [] then [] else [ program ~name:"fur_islands" ~libraries:[ "app"; "fur.client" ] (Fur_tools.Islands.boot model.islands) ]
  in
  lines (List.concat_map app (drawn model) @ islands)

let%fixture shop files =
  Hunt_unit.with_files
    ([ ("web/apps/shop/layout.mlx", "let base = \"/s\""); ("web/apps/shop/index.mlx", ""); ("web/apps/shop/new.mlx", ""); ("web/apps/shop/products/id_.mlx", "");
       ("web/apps/shop/not_found.mlx", ""); ("web/apps/shop/feed_xml.ml", ""); ("web/apps/shop/order.mlx", "type t = int\nlet load () = ()"); ("web/apps/shop/join.mlx", "let submit () t = ()"); ("collections/order.ml", "") ]
    @ files)
    Model.read

let%test "the server's routes: where each page is, and nothing of what it is" =
  let routes = routes (shop []) in
  List.for_all (Hunt_unit.contains routes)
    [ "let shop = Fennec.Of_files.app ~document:Frames.shop ~live:true ~styles:Styles.css ~files:[\"/_apps/shop/main.js\"; \"/_apps/shop__order/main.js\"] ~base:\"/s\" \"shop\" [";
      "(\"/\", \"shop/index\", [])"; "(\"/products/:id\", \"shop/products/id_\", [])"; "(\"/order\", \"shop/order\", [])"; "(\"/feed.xml\", \"shop/feed_xml\", [])"; "Fennec.Web_app.there_are [\"shop\"]" ]
  && not (Hunt_unit.contains routes "Shop.")

let%test "the script of an app has what is seen, and asks the server for the rest" =
  let script = List.assoc "shop" (entries (shop [])) in
  List.for_all (Hunt_unit.contains script) [ "Fur.Router.make ~base:\"/s\" ~not_found:Shop.Not_found.make ()"; "|> Fur.Router.page \"/products/:id\" Shop.Products.Id_.make"; "|> Fur.Router.elsewhere \"/order\""; "root = Shop.Layout.make" ]
  && not (Hunt_unit.contains script "Fur.Router.page \"/order\"")

let%test "the layouts further in stand around each page below them, and are asked in front of it" =
  let of_pack = ("web/apps/shop/p/pack_/layout.mlx", "let access ~pack = Access.mate pack") in
  let model layout = Hunt_unit.with_files [ ("web/apps/shop/layout.mlx", layout); of_pack; ("web/apps/shop/p/pack_/index.mlx", ""); ("web/apps/shop/p/pack_/plan.mlx", "let submit () t = ()"); ("web/apps/shop/p/pack_/feed.ml", "") ] Model.read in
  let live = routes (model "") and still = routes (model "let static = true") in
  let below = "Below (\"/p/:pack\", \"shop/p/pack_/layout\")" in
  List.for_all (Hunt_unit.contains live)
    [ "(\"/p/:pack\", \"shop/p/pack_/index\", [" ^ below ^ "; Asked \"/p/:pack\"])"; "(\"/p/:pack/plan\", \"shop/p/pack_/plan\", [" ^ below ^ "])"; "\"shop/p/pack_/feed\", [" ^ below ^ "])" ]
  && Hunt_unit.contains still ("\"shop/p/pack_/index\", [" ^ below ^ "])")
  && Hunt_unit.contains (List.assoc "shop" (entries (model ""))) "|> Fur.Router.page ~within:[(\"/p/:pack\", Shop.P.Pack_.Layout.make)] ~asked:\"/p/:pack\" \"/p/:pack\" Shop.P.Pack_.Index.make"

let%test "in a live app a page that says itself who may open it stands apart, so that a click asks the server too" =
  let model layout = Hunt_unit.with_files [ ("web/apps/desk/layout.mlx", layout); ("web/apps/desk/pay.mlx", "let access = may Access.pay"); ("web/apps/desk/index.mlx", "") ] Model.read in
  Hunt_unit.contains (routes (model "")) "(\"/pay\", \"desk/pay\", [Apart])" && Hunt_unit.contains (routes (model "")) "(\"/\", \"desk/index\", [])" && not (Hunt_unit.contains (routes (model "let static = true")) "Apart")
  && Hunt_unit.contains (List.assoc "desk" (entries (model ""))) "Fur.Router.page ~apart:true \"/pay\""

let%test "the way in is the page of the app that is called so, or the app that is" =
  let login files = let routes = routes (Hunt_unit.with_files files Model.read) in List.find_opt (Hunt_unit.contains routes) [ "~login:\"/s/login\""; "~login:\"/login\"" ] in
  login [ ("web/apps/shop/layout.mlx", "let base = \"/s\""); ("web/apps/shop/login.mlx", "") ] = Some "~login:\"/s/login\""
  && login [ ("web/apps/porch/layout.mlx", "let base = \"/login\""); ("web/apps/porch/index.mlx", "") ] = Some "~login:\"/login\"" && login [ ("web/apps/shop/layout.mlx", "") ] = None

let%test "in several languages: each script has its texts, a link into another language loads, and the beginning leads to the one of the visitor" =
  let model = Hunt_unit.with_files [ ("texts/de.po", ""); ("texts/pt-BR.po", ""); ("web/apps/shop/layout.mlx", "let base = \"/s\""); ("web/apps/shop/lang_/index.mlx", "") ] Model.read in
  List.for_all (Hunt_unit.contains (routes model)) [ "~langs:true ~to_its_language:true"; "(\"/:lang\", \"shop/lang_/index\", [])"; "~files:[\"/_apps/shop/main.js\"; \"/_apps/shop/de.js\"; \"/_apps/shop/pt-BR.js\"" ]
  && Hunt_unit.contains (List.assoc "shop" (entries model)) "~base:\"/s\" ~fixed:[\"lang\"] ()\n      |> Fur.Router.elsewhere \"/\"\n      |> Fur.Router.page \"/:lang\""
  && List.for_all (Hunt_unit.contains (bundles model)) [ "(targets shop.de.texts.js shop.pt-BR.texts.js)"; "page-texts shop ../../texts shop.bc.js"; "page-texts shop ../../texts)" ]
  && not (Hunt_unit.contains (routes (shop [])) "langs" || Hunt_unit.contains (bundles (shop [])) "texts")

let%test "an app that only machines use is its addresses, without a frame, a script or a sheet" =
  let model = Hunt_unit.with_files [ ("web/apps/api/v1/orders/id_.ml", ""); ("web/theme.css", "") ] Model.read in
  Hunt_unit.contains (routes model) "let api = Fennec.Of_files.app ~styles:Styles.css ~files:[] ~base:\"\" \"api\" [\n  (\"/v1/orders/:id\", \"api/v1/orders/id_\", []) ]"
  && frames model = made && bundles model = ""

let%test "the frame of an app knows what there is for it" =
  let frames files = frames (shop files) in
  Hunt_unit.contains (frames [ ("public/favicon.svg", ""); ("web/theme.css", "") ]) "let shop ctx = Fennec.Document.around ~icons:[\"favicon.svg\"] ~sheet:\"/_apps/shop/main.css\" ctx\n"
  && Hunt_unit.contains (frames [ ("web/apps/shop/script.ts", "") ]) "around ~icons:[] ~script:\"/_apps/shop/vendor.js\" ctx"

let%test "an address is a function, with the base of its app" =
  let paths = paths (shop []) in
  List.for_all (Hunt_unit.contains paths)
    [ "module Shop = struct\n"; "let root = \"/s\" ^/ \"/\"\n"; "let new_ ="; "let products_id ~id = Fur.Router.at \"/s\" \"/products/:id\" [(\"id\", id)]\n" ]

let%test "a page finds what it covers, and in the browser only what is there" =
  let model = shop [ ("web/apps/shop/fennec.mlx", "") ] in
  shared On_the_server model = made ^ "module Fennec = Fennec\nmodule Order = Order\n" && shared In_the_browser model = made ^ "module Order = Order\n"

let%test "what a script begins with is in the rule for it" =
  let model = shop [] in
  let entries = entries model in
  List.map fst entries = [ "shop"; "shop__order" ] && List.for_all (fun (_, text) -> Hunt_unit.contains (bundles model) (Printf.sprintf "%S" text)) entries

let%test "each app has its script and its sheet; a static one no script, a page with a load its own" =
  let live = bundles (shop [ ("web/theme.css", ""); ("web/apps/shop/style.css", "") ]) and still = bundles (Hunt_unit.with_files [ ("web/apps/press/layout.mlx", "let static = true") ] Model.read) in
  List.for_all (Hunt_unit.contains live) [ "(name shop)"; "Fur_csr.start"; "(name shop__order)"; "Pages.Shop.Order.boot ~base:\\\"/s\\\""; "theme.css"; "apps/shop/style.css" ]
  && (not (Hunt_unit.contains live "shop__join")) && still = ""
