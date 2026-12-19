(* See README.md (the package map). [Affected] infers WHICH surface a build's changed files touch —
   backend, web app(s), component(s), route(s), styles, assets, config, or test(s) — purely from the
   trigger paths {!Dune_watch} reports. The dev loop attaches this classification to every agent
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

let find_sub = Dune_watch.find_sub

let starts_with s pfx =
  let lp = String.length pfx in
  String.length s >= lp && String.sub s 0 lp = pfx

let ends_with s suffix =
  let ls = String.length s and lsf = String.length suffix in
  ls >= lsf && String.sub s (ls - lsf) lsf = suffix

let drop_suffix s suffix =
  let ls = String.length s and lsf = String.length suffix in
  if ls >= lsf && String.sub s (ls - lsf) lsf = suffix then String.sub s 0 (ls - lsf) else s

let path_of_trigger s =
  match find_sub s " changed" with
  | Some i -> String.sub s 0 i
  | None -> s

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

(* route-gen's rules: every .mlx of an app but its main/layout; nested folders are segments,
   [x_] a param, [x__] a catch-all, [index] its folder; the app-root catch-all is the 404 page *)
let route_of path =
  let segment file =
    let base = drop_suffix file ".mlx" in
    let n = String.length base in
    if n > 2 && ends_with base "__" then "*" ^ String.sub base 0 (n - 2)
    else if n > 1 && base.[n - 1] = '_' then ":" ^ String.sub base 0 (n - 1)
    else String.map (function '_' -> '-' | c -> c) base
  in
  match Option.map segments (web_rest path) with
  | Some ("apps" :: app :: parts) when parts <> [] && Filename.extension path = ".mlx" -> (
    match parts with
    | [ ("main.mlx" | "layout.mlx") ] -> None
    | [ file ] when ends_with (drop_suffix file ".mlx") "__" -> Some (app, "404")
    | _ ->
      let parts = List.filter (( <> ) "index.mlx") parts in
      Some (app, "/" ^ String.concat "/" (List.map segment parts)))
  | _ -> None

let route_name path = Option.map snd (route_of path)

(* an app's layout or main wraps every page *)
let shell_of path =
  match Option.map segments (web_rest path) with
  | Some [ "apps"; app; ("layout.mlx" | "main.mlx") ] -> Some app
  | _ -> None

(* the pages a changed file flows into: the routes among its dependents, or every page of an app
   whose shell it reaches; labelled "/x" — "app /x" when several apps are reached *)
let reaches_of ~dependents paths =
  let source p = List.mem (Filename.extension p) [ ".ml"; ".mli"; ".mlx" ] in
  let hits =
    List.concat_map
      (fun p ->
        if (not (source p)) || route_of p <> None then []
        else
          let reached = p :: dependents p in
          List.filter_map (fun d -> match shell_of d with Some a -> Some (a, None) | None -> None) reached
          @ List.filter_map (fun d -> match route_of d with Some (a, r) -> Some (a, Some r) | None -> None) reached)
      paths
  in
  let every = uniq (List.filter_map (function a, None -> Some a | _ -> None) hits) in
  let routes = uniq (List.filter_map (function a, Some r when not (List.mem a every) -> Some (a, r) | _ -> None) hits) in
  let several = List.length (uniq (every @ List.map fst routes)) > 1 in
  List.map (fun a -> "every " ^ a ^ " page") every
  @ List.map (fun (a, r) -> if several then a ^ " " ^ r else r) routes

let classify ?(backend = false) ?(dependents = fun _ -> []) triggers =
  let paths = List.map path_of_trigger triggers |> List.filter (fun s -> s <> "") |> uniq in
  let components = List.filter_map component_name paths |> uniq in
  let apps = List.filter_map app_name paths |> uniq in
  let routes = List.filter_map route_name paths |> uniq in
  let reaches = reaches_of ~dependents paths in
  let styles =
    List.exists (fun p -> Filename.extension p = ".scss" || Filename.extension p = ".css") paths
  in
  let assets =
    List.exists
      (fun p ->
        starts_with p "public/" || find_sub p "/public/" <> None || Filename.extension p = ".svg"
        || Filename.extension p = ".png" || Filename.extension p = ".jpg"
        || Filename.extension p = ".jpeg" || Filename.extension p = ".webp")
      paths
  in
  let tests =
    List.filter
      (fun p ->
        starts_with p "test/" || find_sub p "/test/" <> None || find_sub p "_test/" <> None
        || ends_with "_test.ml" (Filename.basename p)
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

let%test "classifies component path" =
  let a = classify [ "examples/site/web/components/greeting.mlx changed" ] in
  a.components = [ "greeting" ] && a.paths = [ "examples/site/web/components/greeting.mlx" ]

let%test "classifies app route" =
  let a = classify [ "examples/site/web/apps/main/products/id_.mlx changed" ] in
  a.apps = [ "main" ] && a.routes = [ "/products/:id" ]

let%test "short is compact" =
  let a = classify ~backend:true [ "examples/site/web/components/nav.mlx changed"; "examples/site/web/apps/main/index.mlx changed" ] in
  Fennec_hunt_unit.str_contains (short a) "backend" && Fennec_hunt_unit.str_contains (short a) "component nav"

let%test "classifies conventional unit test path" =
  let a = classify [ "examples/site/test/http/api_test.ml changed" ] in
  a.tests = [ "examples/site/test/http/api_test.ml" ] && Fennec_hunt_unit.str_contains (short a) "tests"

let%test "an app at the workspace root (an outside project) classifies like one in a subfolder" =
  let a = classify [ "web/components/nav.mlx changed"; "web/apps/shop/blog/slug_.mlx changed"; "public/logo.svg changed" ] in
  a.components = [ "nav" ] && a.apps = [ "shop" ] && a.routes = [ "/blog/:slug" ] && a.assets

let%test "route-gen's rules: layout/main are no routes, index is its folder, x__ a catch-all, root rest__ the 404" =
  let r p = route_name p in
  r "web/apps/shop/layout.mlx" = None && r "web/apps/shop/main.mlx" = None
  && r "web/apps/shop/index.mlx" = Some "/" && r "web/apps/shop/docs/index.mlx" = Some "/docs"
  && r "web/apps/shop/docs/rest__.mlx" = Some "/docs/*rest" && r "web/apps/shop/rest__.mlx" = Some "404"
  && r "web/apps/shop/gift_cards.mlx" = Some "/gift-cards"

let%test "reaches: a component names the routes that use it; one in the layout reaches every page" =
  let dependents = function
    | "web/components/price.mlx" -> [ "web/apps/shop/cart.mlx"; "web/apps/shop/routes.ml"; "server.ml" ]
    | "web/components/nav.mlx" -> [ "web/apps/shop/layout.mlx"; "web/apps/shop/routes.ml" ]
    | _ -> []
  in
  let price = classify ~dependents [ "web/components/price.mlx changed" ] in
  let nav = classify ~dependents [ "web/components/nav.mlx changed" ] in
  price.reaches = [ "/cart" ] && nav.reaches = [ "every shop page" ]
  && Fennec_hunt_unit.str_contains (short price) "component price; reaches /cart"

let%test "reaches: across apps the routes say which app; a changed route reaches nothing beyond itself" =
  let dependents = function
    | "web/components/badge.mlx" -> [ "web/apps/shop/cart.mlx"; "web/apps/admin/users.mlx" ]
    | _ -> [ "should not be asked" ]
  in
  (classify ~dependents [ "web/components/badge.mlx changed" ]).reaches = [ "shop /cart"; "admin /users" ]
  && (classify ~dependents [ "web/apps/shop/cart.mlx changed" ]).reaches = []
