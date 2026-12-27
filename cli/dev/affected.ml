(* See README.md (the package map). [Affected] infers WHICH surface a build's changed files touch —
   backend, web app(s), component(s), route(s), styles, assets, config, or test(s) — purely from the
   paths. The dev loop attaches this classification to every agent
   verdict, so a hook/agent learns the blast radius of its edit without re-deriving it. Pure + total. *)
type t = {
  paths : string list;
  components : string list;
  apps : string list;
  routes : string list;
  reaches : string list;
  styles : bool;
  assets : bool;
  tests : string list;
  backend : bool;
  config : bool;
}

let find_sub = Diagnostics.find_sub

let starts_with s pfx =
  let lp = String.length pfx in
  String.length s >= lp && String.sub s 0 lp = pfx

let ends_with s suffix =
  let ls = String.length s and lsf = String.length suffix in
  ls >= lsf && String.sub s (ls - lsf) lsf = suffix

let drop_suffix s suffix =
  let ls = String.length s and lsf = String.length suffix in
  if ls >= lsf && String.sub s (ls - lsf) lsf = suffix then String.sub s 0 (ls - lsf) else s

let uniq xs =
  let rec go seen = function
    | [] -> List.rev seen
    | x :: xs -> if List.mem x seen then go seen xs else go (x :: seen) xs
  in
  go [] xs

(* the part of [path] under its app's [web/] folder — wherever the app sits in the workspace (the
   workspace root itself, examples/site, …) *)
let web_rest path =
  if starts_with path "web/" then Some (String.sub path 4 (String.length path - 4))
  else
    match find_sub path "/web/" with
    | Some i -> Some (String.sub path (i + 5) (String.length path - i - 5))
    | None -> None

let segments s = String.split_on_char '/' s |> List.filter (( <> ) "")

let component_name path =
  match web_rest path with
  | Some rest when starts_with rest "components/" && Filename.extension path = ".mlx" ->
    Some (drop_suffix (Filename.basename path) ".mlx")
  | _ -> None

let app_name path =
  match Option.map segments (web_rest path) with
  | Some ("apps" :: app :: _ :: _) -> Some app
  | _ -> None

(* the app of a page and its path, "404" for the page of what is not there *)
let route_of path =
  match Option.map segments (web_rest path) with
  | Some ("apps" :: app :: (_ :: _ as file)) ->
    if file = [ "not_found.mlx" ] then Some (app, "404")
    else Option.map (fun page -> (app, Fur_tools.Routes.pattern page)) (Fur_tools.Routes.segments (String.concat "/" file))
  | _ -> None

let route_name path = Option.map snd (route_of path)

let%test "a page is its path: a layout is no route, index is its folder, rest__ all below, not_found the 404" =
  let r p = route_name p in
  r "web/apps/shop/layout.mlx" = None
  && r "web/apps/shop/index.mlx" = Some "/" && r "web/apps/shop/docs/index.mlx" = Some "/docs"
  && r "web/apps/shop/docs/rest__.mlx" = Some "/docs/*" && r "web/apps/shop/not_found.mlx" = Some "404"
  && r "web/apps/shop/gift_cards.mlx" = Some "/gift-cards"

(* a layout is around every page below its folder: the app, and that part of its addresses *)
let shell_of path =
  match Option.map segments (web_rest path) with
  | Some ("apps" :: app :: (_ :: _ as file)) when Filename.basename path = "layout.mlx" ->
    let folders = List.filteri (fun i _ -> i < List.length file - 1) file in
    Some (app, Fur_tools.Routes.(pattern (List.map segment folders)))
  | _ -> None

(* the pages a changed file flows into: the routes among its dependents, or every page of an app
   whose shell it reaches, or all below a layout further in; labelled "/x" — "app /x" when several apps are reached *)
let reaches_of ~dependents paths =
  let source p = List.mem (Filename.extension p) [ ".ml"; ".mli"; ".mlx" ] in
  let hits =
    List.concat_map
      (fun p ->
        if (not (source p)) || route_of p <> None then []
        else
          let reached = p :: dependents p in
          List.filter_map (fun d -> Option.map (fun (a, part) -> (a, `Below part)) (shell_of d)) reached
          @ List.filter_map (fun d -> Option.map (fun (a, r) -> (a, `Page r)) (route_of d)) reached)
      paths
  in
  let below part r = part = "/" || r = part || starts_with r (part ^ "/") in
  let parts = uniq (List.filter_map (function a, `Below part -> Some (a, part) | _ -> None) hits) in
  let every = List.filter (fun (a, part) -> not (List.exists (fun (b, outer) -> a = b && part <> outer && below outer part) parts)) parts in
  let is_said a r = List.exists (fun (b, part) -> a = b && below part r) every in
  let routes = uniq (List.filter_map (function a, `Page r when not (is_said a r) -> Some (a, r) | _ -> None) hits) in
  let several = List.length (uniq (List.map fst every @ List.map fst routes)) > 1 in
  List.map (fun (a, part) -> if part = "/" then "every " ^ a ^ " page" else Printf.sprintf "every %s page below %s" a part) every
  @ List.map (fun (a, r) -> if several then a ^ " " ^ r else r) routes

let classify ?(backend = false) ?(dependents = fun _ -> []) paths =
  let paths = uniq paths in
  let components = List.filter_map component_name paths |> uniq in
  let apps = List.filter_map app_name paths |> uniq in
  let routes = List.filter_map route_name paths |> uniq in
  let reaches = reaches_of ~dependents paths in
  let styles =
    List.exists (fun p -> Filename.extension p = ".scss" || Filename.extension p = ".css") paths
  in
  let assets =
    (* a picture of private/ is the server's *)
    List.exists
      (fun p ->
        (not (starts_with p "private/" || find_sub p "/private/" <> None)) &&
        (starts_with p "public/" || find_sub p "/public/" <> None || Filename.extension p = ".svg"
        || Filename.extension p = ".png" || Filename.extension p = ".jpg"
        || Filename.extension p = ".jpeg" || Filename.extension p = ".webp"))
      paths
  in
  let tests =
    List.filter
      (fun p ->
        starts_with p "test/" || find_sub p "/test/" <> None || find_sub p "_test/" <> None
        || ends_with p "_test.ml"
        || Filename.basename p = "dune" && find_sub p "test" <> None)
      paths
    |> uniq
  in
  let config =
    List.exists
      (fun p ->
        Filename.basename p = "dune" || Filename.basename p = "dune-project" || Filename.extension p = ".opam")
      paths
  in
  { paths; components; apps; routes; reaches; styles; assets; tests; backend; config }

let%test "classifies component path" =
  let a = classify [ "examples/site/web/components/greeting.mlx" ] in
  a.components = [ "greeting" ] && a.paths = [ "examples/site/web/components/greeting.mlx" ]

let%test "classifies app route" =
  let a = classify [ "examples/site/web/apps/main/products/id_.mlx" ] in
  a.apps = [ "main" ] && a.routes = [ "/products/:id" ]

let%test "an app at the workspace root (an outside project) classifies like one in a subfolder" =
  let a = classify [ "web/components/nav.mlx"; "web/apps/shop/blog/slug_.mlx"; "public/logo.svg" ] in
  a.components = [ "nav" ] && a.apps = [ "shop" ] && a.routes = [ "/blog/:slug" ] && a.assets

let%test "pictures of the pages, not those of the server" =
  let assets path = (classify [ path ]).assets in
  assets "public/logo.svg" && assets "web/apps/shop/fox.png" && not (assets "private/seal.png") && not (assets "examples/shop/private/seal.png")

let%test "a test is one by its folder or its name" = (classify [ "lib/price_test.ml"; "lib/latest.ml" ]).tests = [ "lib/price_test.ml" ]

let%test "reaches: across apps the routes say which app; a changed route reaches nothing beyond itself" =
  let dependents = function
    | "web/components/badge.mlx" -> [ "web/apps/shop/cart.mlx"; "web/apps/admin/users.mlx" ]
    | _ -> [ "should not be asked" ]
  in
  (classify ~dependents [ "web/components/badge.mlx" ]).reaches = [ "shop /cart"; "admin /users" ]
  && (classify ~dependents [ "web/apps/shop/cart.mlx" ]).reaches = []

let short t =
  let parts = ref [] in
  let add s = parts := s :: !parts in
  if t.backend then add "backend";
  if t.components <> [] then add ("component " ^ String.concat ", " t.components);
  if t.routes <> [] then add ("route " ^ String.concat ", " t.routes);
  if t.apps <> [] then add ("app " ^ String.concat ", " t.apps);
  (match t.reaches with
   | [] -> ()
   | rs ->
     let shown = List.filteri (fun i _ -> i < 6) rs and more = List.length rs - 6 in
     add ("reaches " ^ String.concat ", " shown ^ if more > 0 then Printf.sprintf " (+%d)" more else ""));
  if t.styles then add "styles";
  if t.assets then add "assets";
  if t.tests <> [] then add "tests";
  if t.config then add "config";
  let parts = List.rev !parts in
  match parts with
  | [] -> ""
  | _ -> String.concat "; " parts

let%test "short is compact" =
  let a = classify ~backend:true [ "examples/site/web/components/nav.mlx"; "examples/site/web/apps/main/index.mlx" ] in
  Hunt_unit.contains (short a) "backend" && Hunt_unit.contains (short a) "component nav"

let%test "classifies conventional unit test path" =
  let a = classify [ "examples/site/test/http/api_test.ml" ] in
  a.tests = [ "examples/site/test/http/api_test.ml" ] && Hunt_unit.contains (short a) "tests"

let%test "reaches: a layout further in is around the pages below it, and one around the app around all" =
  let inner = "web/apps/shop/p/pack_/layout.mlx" and outer = "web/apps/shop/layout.mlx" in
  let dependents = function
    | "web/components/tabs.mlx" -> [ inner; "web/apps/shop/p/pack_/plan.mlx"; "web/apps/shop/about.mlx" ]
    | "web/components/logo.mlx" -> [ inner; outer; "web/apps/shop/about.mlx" ]
    | _ -> []
  in
  reaches_of ~dependents [ inner ] = [ "every shop page below /p/:pack" ]
  && reaches_of ~dependents [ "web/components/tabs.mlx" ] = [ "every shop page below /p/:pack"; "/about" ]
  && reaches_of ~dependents [ "web/components/logo.mlx" ] = [ "every shop page" ]

let%test "reaches: a component names the routes that use it; one in the layout reaches every page" =
  let dependents = function
    | "web/components/price.mlx" -> [ "web/apps/shop/cart.mlx"; "web/apps/shop/routes.ml"; "server.ml" ]
    | "web/components/nav.mlx" -> [ "web/apps/shop/layout.mlx"; "web/apps/shop/routes.ml" ]
    | _ -> []
  in
  let price = classify ~dependents [ "web/components/price.mlx" ] in
  let nav = classify ~dependents [ "web/components/nav.mlx" ] in
  price.reaches = [ "/cart" ] && nav.reaches = [ "every shop page" ]
  && Hunt_unit.contains (short price) "component price; reaches /cart"
