type page = Drawn of Who.t | Page of Who.t * Paw.t | Address of Who.t * (string * string option * Paw.t) list
type t = { mount : Fur.Mount.t option; layout : Who.t; login : string option; styles : string; pages : (string * page) list }

let part conn name = Option.value (Paw.Conn.path_param conn name) ~default:""

(* set once a page that its app draws has been asked for *)
let known : unit Paw.Assigns.key = Paw.Assigns.key "fennec.page"

(* Set once the [access] of such a page has said that there is nothing here. The app draws its own page for that, with its layout, when its drawing
   says so: the first one does, and the second is that page. *)
let missing : bool ref Paw.Assigns.key = Paw.Assigns.key "fennec.missing"

let ask_of_drawn who conn =
  ignore (Paw.Conn.assign conn known ());
  match Who.before who Fun.id conn with conn -> conn | exception Fur.Missing -> Paw.Conn.assign conn missing (ref true)

let or_missing (mount : Fur.Mount.t) =
  let root () =
    match Option.bind (Paw.Conn.current ()) (fun conn -> Paw.Conn.get conn missing) with
    | Some still when !still -> fun () -> still := false; raise Fur.Missing
    | _ -> mount.root ()
  in
  { mount with root }

(* A socket has no page, so no page says who may open it. It is for the apps that are live: whoever none of them lets in gets none, wherever
   it is mounted. The one that reloads a page while it is written has nothing of the app, and the page for signing in needs it too. *)
let sockets inside apps endpoint =
  let live = List.filter (fun app -> match app.mount with Some (mount : Fur.Mount.t) -> not mount.static | None -> false) apps in
  let asked = if live = [] then apps else live in
  if not (List.for_all (fun app -> Who.is_closed app.layout) asked) then endpoint
  else
    let is_socket conn = Paw.Conn.path conn <> Fennec_host.Livereload_page.endpoint && match Paw.Conn.req_header conn "upgrade" with Some it -> String.lowercase_ascii it = "websocket" | None -> false in
    let lets_in conn app =
      match Who.before app.layout Fun.id conn with _ -> true | exception (Fur.Forbidden _ | Fur.Missing) -> false
    in
    let refuse = inside (List.hd asked) Who.anybody Fun.id in
    Paw.use_matched (fun conn -> if is_socket conn && not (List.exists (lets_in conn) asked) then refuse conn else conn) endpoint

let add ?head apps endpoint =
  (* what is mounted deeper is asked first, or the one at / would say that it has no such page *)
  let deeper (_, (a : Fur.Mount.t)) (_, (b : Fur.Mount.t)) = compare (String.length b.base) (String.length a.base) in
  let drawn = List.stable_sort deeper (List.filter_map (fun app -> Option.map (fun mount -> (app, mount)) app.mount) apps) in
  let rec check = function
    | (_, (a : Fur.Mount.t)) :: ((_, (b : Fur.Mount.t)) :: _ as rest) ->
      if a.base = b.base then
        invalid_arg
          (Printf.sprintf "the apps %s and %s are both at %s of one endpoint, so nobody would see the second one. Write `let base = \"/%s\"` in web/apps/%s/layout.mlx, or give it an endpoint of its own."
             a.app b.app (if a.base = "" then "/" else a.base) b.app b.app);
      check rest
    | _ -> ()
  in
  check drawn;
  let address pattern (meth, doc, serve) =
    (match meth with "post" -> Paw.post ?body:None | "put" -> Paw.put ?body:None | "delete" -> Paw.delete ?body:None | "patch" -> Paw.patch ?body:None | _ -> Paw.get)
      ?doc pattern serve
  in
  let login app = match app.login with None -> List.find_map (fun app -> app.login) apps | its_own -> its_own in
  let inside app = Who.inside ~layout:app.layout ~login:(login app) in
  let page app endpoint = function
    | pattern, Page (who, serve) -> Paw.form pattern (inside app who serve) endpoint
    | pattern, Address (who, answers) ->
      List.fold_left (fun endpoint (meth, doc, serve) -> address pattern (meth, doc, inside app who serve) endpoint) endpoint answers
    (* it stands here only to come before a pattern that would take its address, and leaves the answer to its app *)
    | pattern, Drawn who -> Paw.get pattern (inside app who (ask_of_drawn who)) endpoint
  in
  let pages endpoint app = List.fold_left (page app) endpoint app.pages in
  let rest endpoint (app, (mount : Fur.Mount.t)) =
    let at = if mount.base = "" then "/" else mount.base in
    (* the layout stands around "not found" too, so that is no more open than the rest *)
    let closed = Paw.under [ at ] (inside app Who.anybody Fun.id) in
    let endpoint = if Who.is_closed app.layout then Paw.use (fun conn -> if Paw.Conn.get conn known = None then closed conn else conn) endpoint else endpoint in
    Paw.app ~at (Fur_ssr.handler ~styles:app.styles ?head_extra:head ~mounts:[ or_missing mount ]) endpoint
  in
  let endpoint = match List.map fst drawn with [] -> endpoint | drawn -> sockets inside drawn endpoint in
  (* first the addresses of all of them: an app says of what is below its base that it is not there, and another one may have a page there *)
  List.fold_left rest (List.fold_left pages endpoint apps) drawn

let%fixture seen = Drawn Who.anybody

let%fixture app ?(base = "") ?(static = true) ?(layout = Who.anybody) ?login name pages =
  let router = Fur.Router.make ~base ~not_found:(fun () () -> Fur.text ("not in " ^ name)) () in
  let router = List.fold_left (fun router (pattern, serve) -> match serve with
    | Drawn _ -> Fur.Router.page pattern (fun () () -> Fur.text (name ^ " shows " ^ Fur.pathname ())) router
    | _ -> Fur.Router.elsewhere pattern router) router pages in
  { layout; login; styles = ""; pages = List.map (fun (pattern, serve) -> ((if pattern = "/" && base <> "" then base else base ^ pattern), serve)) pages;
    mount = Some { base; root = (fun () () -> Fur.outlet ()); router; document = (fun ctx -> Fur.raw ctx.body); app = name; static } }

let%fixture says text conn = Paw.Conn.text conn (text ^ part conn "id")
let%fixture serves text = Page (Who.anybody, says text)

let%fixture answer apps =
  let handler = Paw.Endpoint.handler (add apps (Paw.endpoint ())) in
  fun ?(meth = Paw.Http.GET) path ->
    match Paw.Conn.resp (handler (Paw.Conn.make (Paw.Http.make_request ~meth ~path ()))) with
    | Some answer -> (answer.Paw.Http.status, answer.body)
    | None -> (0, "nobody answered")

let%test "each address has its own page, whichever kind the one behind it is" =
  let answer = answer [ app "shop" [ ("/", seen); ("/new", serves "form"); ("/about", seen); ("/:id", serves "record ") ] ] in
  answer "/" = (200, "<!doctype html>shop shows /") && answer "/about" = (200, "<!doctype html>shop shows /about") && answer "/new" = (200, "form")
  && answer ~meth:POST "/new" = (200, "form") && answer "/7" = (200, "record 7") && answer "/a/b" = (404, "<!doctype html>not in shop")

let%test "an app below another one has its addresses, in whatever order they are named" =
  let answer = answer [ app "front" [ ("/", seen) ]; app ~base:"/desk" "desk" [ ("/", seen); ("/:id", serves "record ") ] ] in
  answer "/desk" = (200, "<!doctype html>desk shows /desk") && answer "/desk/7" = (200, "record 7") && answer "/desk/a/b" = (404, "<!doctype html>not in desk")
  && answer "/x" = (404, "<!doctype html>not in front")

let%test "a page may be below the base of another app" =
  let answer = answer [ app ~base:"/p" "tool" [ ("/:pack", seen) ]; app "door" [ ("/p", serves "home"); ("/p/:id/settings", serves "settings of ") ] ] in
  answer "/p" = (200, "home") && answer "/p/7" = (200, "<!doctype html>tool shows /p/7") && answer "/p/7/settings" = (200, "settings of 7") && answer "/p/7/x" = (404, "<!doctype html>not in tool")

let%test "an app without pages stands beside others, and says nothing of what it does not have" =
  let api = { (app "api" [ ("/v1/orders/:id", Address (Who.anybody, [ ("get", None, says "order ") ])) ]) with mount = None } in
  let alone = answer [ api ] and beside = answer [ app "shop" [ ("/", seen) ]; api ] in
  alone "/v1/orders/7" = (200, "order 7") && fst (alone "/x") = 0 && beside "/v1/orders/7" = (200, "order 7") && beside "/x" = (404, "<!doctype html>not in shop")

let%test "two apps at one place are told" = match add [ app "a" []; app "b" [] ] (Paw.endpoint ()) with _ -> false | exception Invalid_argument _ -> true

let%test "an address for machines answers the methods that it has, and the server can say which these are" =
  let apps = [ app "shop" [ ("/orders/:id", Address (Who.anybody, [ ("get", Some "one order", says "order "); ("delete", None, says "gone ") ])); ("/:page", seen) ] ] in
  let answer = answer apps in
  answer "/orders/7" = (200, "order 7") && answer ~meth:DELETE "/orders/7" = (200, "gone 7") && fst (answer ~meth:POST "/orders/7") = 0
  && Paw.Endpoint.allowed_methods (add apps (Paw.endpoint ())) ~path:"/orders/7" = [ GET; DELETE ]

let%fixture guests_no () = Who.asks (fun conn -> if Paw.Conn.query_string conn <> "me" then raise (Fur.Forbidden "Sign in first"))

let%test "a closed layout closes its pages, its forms, its addresses and what is not there; the way in is open" =
  let answer =
    answer
      [ app ~base:"/desk" ~layout:(guests_no ()) ~login:"/desk/login" "desk"
          [ ("/", seen); ("/login", Drawn (Who.opened Who.anybody)); ("/new", serves "form"); ("/feed", Address (Who.anybody, [ ("get", None, says "feed") ])) ];
        app "front" [ ("/", seen) ] ]
  in
  List.for_all (fun path -> fst (answer path) = 302) [ "/desk"; "/desk/"; "//desk"; "/desk/new"; "/desk/feed"; "/desk/x"; "/desk/a/b" ]
  && fst (answer ~meth:POST "/desk/new") <> 200
  && answer "/desk/login" = (200, "<!doctype html>desk shows /desk/login") && answer "/" = (200, "<!doctype html>front shows /") && fst (answer "/x") = 404

let%test "a page is asked itself, also where the app is open" =
  let answer = answer [ app ~login:"/in" "shop" [ ("/", seen); ("/in", seen); ("/mine", Drawn (guests_no ())) ] ] in
  fst (answer "/") = 200 && fst (answer "/mine") = 302 && fst (answer ~meth:HEAD "/mine") <> 200

let%test "what a page says is not there is the app's own page for that, with its layout" =
  let nobody's = Who.asks (fun _ -> raise Fur.Missing) in
  let app = app "shop" [ ("/", seen); ("/order", Drawn nobody's) ] in
  let framed = { app with mount = Option.map (fun (mount : Fur.Mount.t) -> { mount with root = (fun () () -> Fur.h "main" [] [ Fur.outlet () ]) }) app.mount } in
  let answer = answer [ framed ] in
  answer "/order" = (404, "<!doctype html><main>not in shop</main>") && answer "/" = (200, "<!doctype html><main>shop shows /</main>")

let%test "a socket is for the live apps: closed with all of them, open with one, and a page there is asked as ever" =
  let opens ?(headers = [ ("Upgrade", "WebSocket") ]) ?(path = "/websocket") apps =
    let endpoint = Paw.endpoint () |> Paw.get path (fun conn -> Paw.Conn.text conn "socket") |> add apps in
    let conn = Paw.Conn.make (Paw.Http.make_request ~headers ~meth:GET ~path ()) in
    match Paw.Conn.resp (Paw.Endpoint.handler endpoint conn) with
    | Some answer -> answer.Paw.Http.body = "socket"
    | None | (exception Fur.Forbidden _) -> false
  in
  let porch = app ~base:"/login" ~login:"/login" "porch" [ ("/", seen) ] in
  let book layout = app ~static:false ?layout "book" [ ("/", seen) ] in
  (not (opens [ porch; book (Some (guests_no ())) ]))
  && opens [ porch; book None ]
  && opens [ book (Some (guests_no ())); app ~static:false ~base:"/front" "front" [ ("/", seen) ] ]
  && (not (opens [ app ~layout:(guests_no ()) "desk" [ ("/", seen) ] ]))
  && opens ~headers:[] [ book (Some (guests_no ())) ] && opens ~path:Fennec_host.Livereload_page.endpoint [ book (Some (guests_no ())) ]
