open Fur

let%test "root" =
  Matcher.match_one ~pattern:"/" "/" = Some []

let%test "exact" =
  Matcher.match_one ~pattern:"/about" "/about" = Some []

let%test "named param" =
  Matcher.match_one ~pattern:"/users/:id" "/users/42" = Some [("id","42")]

let%test "two params" =
  Matcher.match_one ~pattern:"/p/:a/:b" "/p/x/y" = Some [("a","x");("b","y")]

let%test "catch-all" =
  Matcher.match_one ~pattern:"/files/*" "/files/a/b" = Some [("*","a/b")]

let%test "no match (len)" =
  Matcher.match_one ~pattern:"/users/:id" "/users" = None

let%test "no match (lit)" =
  Matcher.match_one ~pattern:"/a" "/b" = None

let%test "trailing slash normalizes" =
  Matcher.match_one ~pattern:"/about" "/about/" = Some []

let%test "find first-match" =
  let table = [("/", `Home); ("/products", `List); ("/products/:id", `Show)] in
  Matcher.find table "/products" = Some (`List, [])

let%test "find param" =
  let table = [("/", `Home); ("/products", `List); ("/products/:id", `Show)] in
  Matcher.find table "/products/7" = Some (`Show, [("id","7")])

let%test "param accessor" =
  Matcher.param [("id","7")] "id" = Some "7"

(* the documented invariant for ANY path: splitting yields only non-empty segments (so leading,
   trailing, and doubled slashes never produce an empty segment that would corrupt matching). *)
(* a table, not a let%prop: fur's core ships to the browser, and the property runtime's qcheck-core
   drags unix.cma (force-linked) into every client bundle *)
let%test "segments are always non-empty" =
  List.for_all
    (fun path -> List.for_all (fun seg -> seg <> "") (Matcher.segments path))
    [ ""; "/"; "//"; "///"; "a"; "/a"; "a/"; "/a/"; "//a//b//"; "/a/b/c"; "?"; "/?x=1"; "/a?b"; "/#f"; "/a/#/b"; " "; "/ /"; "/é/日本" ]

let%test_unit "relativize strips base" =
  Hunt_unit.check_eq "relativize strips base"
    ~expected:"/products" ~got:(Router.relativize "/shop" "/shop/products")

let%test_unit "relativize base->root" =
  Hunt_unit.check_eq "relativize base->root"
    ~expected:"/" ~got:(Router.relativize "/shop" "/shop")

let%test_unit "absolutize prefixes" =
  Hunt_unit.check_eq "absolutize prefixes"
    ~expected:"/shop/products" ~got:(Router.absolutize "/shop" "/products")

let%test_unit "absolutize root->base" =
  Hunt_unit.check_eq "absolutize root->base"
    ~expected:"/shop" ~got:(Router.absolutize "/shop" "/")

let%test "relativize: a base ends where a name does" =
  Router.relativize "/admin" "/administrator" = "/administrator"

let%test "a page is the same one however its path is written, and what it reads of it, too" =
  let dummy _ = fun () -> text "" in
  let shop = Router.make ~base:"/shop" () |> Router.page "/" dummy |> Router.page "/products/:id" dummy in
  Router.activate shop;
  let mount base router = { Mount.base; root = (fun () () -> text ""); router; document = (fun _ -> text ""); app = base; static = false } in
  let mounts = [ mount "" (Router.make ()); mount "/shop" shop ] in
  let base_of path = Option.map (fun (m : Mount.t) -> m.base) (Mount.of_path mounts path) in
  List.for_all
    (fun path ->
      Router.set_path shop (path ^ "?page=2");
      Router.current_path shop = "/products/7" && query "page" = Some "2" && base_of path = Some "/shop")
    [ "/shop/products/7"; "//shop/products/7"; "/shop/./products//7/"; "/x/../%73hop/products/%37" ]
  && base_of "/shop" = Some "/shop" && base_of "/shop/" = Some "/shop" && base_of "/shopping" = Some "" && base_of "/shop%2Fproducts" = Some ""

let%test_unit "root base passthrough" =
  Hunt_unit.check_eq "root base passthrough"
    ~expected:"/x" ~got:(Router.relativize "" "/x")

let%test_unit "reverse build" =
  let dummy _ = fun () -> text "" in
  let t = Router.make ~base:"/shop" ()
          |> Router.page ~name:"product" "/products/:id" dummy
          |> Router.page ~name:"home" "/" dummy in
  Hunt_unit.check_eq "reverse build"
    ~expected:"/products/7" ~got:(Router.build t "product" [("id","7")])

let%test_unit "href base-prefixed" =
  let dummy _ = fun () -> text "" in
  let t = Router.make ~base:"/shop" ()
          |> Router.page ~name:"product" "/products/:id" dummy
          |> Router.page ~name:"home" "/" dummy in
  Hunt_unit.check_eq "href base-prefixed"
    ~expected:"/shop/products/7" ~got:(Router.href t "product" [("id","7")])

let%test_unit "typed path" =
  let dummy _ = fun () -> text "" in
  let t = Router.make ~base:"/shop" ()
          |> Router.page ~name:"product" "/products/:id" dummy
          |> Router.page ~name:"home" "/" dummy in
  Router.activate t;
  Hunt_unit.check_eq "typed path"
    ~expected:"/shop/products/7" ~got:(Router.path t "/products/%d" 7)

let%test_unit "a link is read as what it was made of" =
  let page hole = fun () -> fun () -> text (Option.value (param hole) ~default:"-") in
  let t =
    Router.make ~base:"/shop" () |> Router.page "/" (page "") |> Router.page ~name:"tag" "/tags/:tag" (page "tag")
    |> Router.page ~name:"docs" "/docs/*" (page "*")
  in
  Router.activate t;
  let page_at link = Router.set_path t link; to_html (Router.outlet t) in
  let there what link expected shown =
    Hunt_unit.check_eq what ~show:Fun.id ~expected ~got:link;
    Hunt_unit.check_eq (what ^ ", its page") ~show:Fun.id ~expected:(to_html (text shown)) ~got:(page_at link);
    Hunt_unit.check (what ^ ", where one is") (pathname () = link)
  in
  there "a name" (href "tag" [ ("tag", "AC/DC") ]) "/shop/tags/AC%2FDC" "AC/DC";
  there "the same by a format" (p "/tags/%s" "AC/DC") "/shop/tags/AC%2FDC" "AC/DC";
  there "the same of a file" (Router.at "/shop" "/tags/:tag" [ ("tag", "AC/DC") ]) "/shop/tags/AC%2FDC" "AC/DC";
  there "letters" (p "/tags/%s" "gr\195\188n & it's 50%?") "/shop/tags/gr%C3%BCn%20&%20it's%2050%25%3F" "gr\195\188n & it's 50%?";
  there "a part of a name" (p "/tags/no-%d" 7) "/shop/tags/no-7" "no-7";
  there "a rest" (p "/docs/%s" "a/b c") "/shop/docs/a/b%20c" "a/b c";
  there "the same rest" (href "docs" [ ("*", "a/b c") ]) "/shop/docs/a/b%20c" "a/b c";
  Hunt_unit.check_eq "a query" ~show:Fun.id ~expected:"/shop/tags/x?q=a%26b#top" ~got:(p "/tags/%s?q=%s#top" "x" "a&b");
  Hunt_unit.check_eq "a value that no path has is no mistake of the link" ~show:Fun.id ~expected:"/shop/tags" ~got:(p "/tags/%s" "");
  Hunt_unit.check "a typo is one" (match p "/tgas/%s" "x" with _ -> false | exception Failure why -> Hunt_unit.contains why "/tgas/x");
  ignore (page_at "/shop/nowhere/a%20b");
  Hunt_unit.check_eq "what no page takes" ~expected:(Some "nowhere/a b") ~got:(param "*")

let%test "an app handles only its own routes: a server page on the same host is a full load" =
  let dummy _ = fun () -> text "" in
  let root = Router.make () |> Router.page "/p/:pack" dummy |> Router.page "/p/:pack/b/:board" dummy
             |> Router.page "/docs/*" dummy in
  let shop = Router.make ~base:"/shop" () |> Router.page "/" dummy |> Router.page "/products/:id" dummy in
  Router.handles root "/p/sand" && Router.handles root "/p/sand/b/7?card=3#top" && Router.handles root "/docs/a/b"
  && (not (Router.handles root "/p/sand/settings")) && (not (Router.handles root "/logout"))
  && Router.handles shop "/shop" && Router.handles shop "/shop/products/7"
  && (not (Router.handles shop "/shop/cart"))
  && Router.handles shop "/shop/" && (not (Router.handles root "//p/sand")) && not (Router.handles root "https://p/sand")
  (* only paths under the app's base: "/new" is not the tool's "/:pack" *)
  && (let tool = Router.make ~base:"/p" () |> Router.page "/:pack" dummy in
      Router.handles tool "/p/sand" && (not (Router.handles tool "/new")) && not (Router.handles tool "/px/sand"))

let%test_unit "ext raw" =
  Hunt_unit.check_eq "ext raw"
    ~expected:"/admin/3" ~got:(Router.ext "/admin/%d" 3)

let%test "pathname: the current path, absolute, without its query" =
  let r = Router.make ~base:"/p" () in
  Router.activate r;
  Router.set_path r "/p/den/7?tab=notes";
  let a = pathname () in
  Router.set_path r "/p";
  a = "/p/den/7" && (pathname () = "/p" || pathname () = "/p/")

(* search params: decoded like a form (%XX, '+'), a bare key is "", a malformed escape stays literal *)
let%test "Router.parse_query decodes like a form" =
  Router.parse_query "slow=1&q=two+words&x=a%20b%2Fc&flag&bad=%zz&tail=%4" =
    [ ("slow", "1"); ("q", "two words"); ("x", "a b/c"); ("flag", ""); ("bad", "%zz"); ("tail", "%4") ]
  && Router.parse_query "" = []

(* a target's query never reaches route matching; it feeds query/query_params, reactively *)
let%test "set_path splits the target: routes see the path, query sees the search" =
  let r = Router.make ~base:"/app" () in
  Router.activate r;
  Router.set_path r "/app/den/oasis?slow=1&who=fen#bottom";
  let path1 = Router.current_path r and slow1 = query "slow" and who1 = query "who" in
  let seen = ref [] in
  let stop = watch (fun () -> seen := query "slow" :: !seen) in
  Router.set_path r "/app/den/oasis";
  stop ();
  path1 = "/den/oasis" && slow1 = Some "1" && who1 = Some "fen"
  && Router.current_path r = "/den/oasis" && query "slow" = None
  && List.hd !seen = None

(* per-request Router isolation: the SSR driver activates a per-request CLONE of the app router (its own
   path signal), so two concurrent requests to one app never share the current path (a wrong-route
   hazard). A later render must start fresh, not inherit the prior render's path. *)
let%test "Router active app + path are per-context — a fresh render does not inherit the prior route" =
  let r = Router.make ~base:"" () in
  let _ =
    Data.with_context (fun () ->
        Router.activate (Router.clone_for_render r);
        Router.set_path (Router.current ()) "/was-here")
  in
  let fresh =
    Data.with_context (fun () ->
        Router.activate (Router.clone_for_render r);
        Router.current_path (Router.current ()))
  in
  fresh = "/"

(* the tail a catch-all page reads as [rest] is the SAME shape whether the page is a matched nested
   catch-all (/docs/* → "a/b") or the root not-found fallback: no leading slash, so a template's
   "/{rest}" renders "/a/b", never "//a/b" *)
let%test "Router: the not-found tail and a matched catch-all tail share one shape (no leading slash)" =
  let tail_at path =
    Data.with_context (fun () ->
        let r =
          Router.make ~base:"" ~not_found:(fun () () -> text (Router.param_or "*" "?")) ()
          |> Router.page "/docs/*" (fun () () -> text (Router.param_or "*" "?"))
        in
        let r = Router.clone_for_render r in
        Router.activate r;
        Router.set_path r path;
        ignore (to_html (Router.outlet r));
        (Router.param_or "*" "?", Router.rendered_not_found r))
  in
  tail_at "/docs/a/b" = ("a/b", false) && tail_at "/nope/x" = ("nope/x", true)
