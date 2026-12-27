module Translations = Fennec_translations

type answer = { on : string; doc : string option; takes : int option; run : Paw.t }
type page = Drawn of Who.t | Page of Who.t * (string -> Paw.t) | Address of Who.t * answer list
type t = { name : string; mount : Fur.Mount.t option; layout : Who.t; lang : unit -> string option; login : string option; wrong : (status:int -> why:string -> Fur.Router.page) option; styles : string; live : bool; files : string list; pages : (string * page) list }

let addresses app = List.filter_map (function at, Address _ -> Some at | _ -> None) app.pages

let part conn name = Option.value (Paw.Conn.path_param conn name) ~default:""

(* set once a page that its app draws has been asked for *)
let known : unit Paw.Assigns.key = Paw.Assigns.key "fennec.page"

(* Set once the [access] of such a page has said that there is nothing here. The app draws its own page for that, with its layout, when its drawing
   says so: the first one does, and the second is that page. *)
let missing : bool ref Paw.Assigns.key = Paw.Assigns.key "fennec.missing"

let not_there conn =
  ignore (Paw.Conn.assign conn known ());
  Paw.Conn.assign conn missing (ref true)

let ask_of_drawn who conn =
  ignore (Paw.Conn.assign conn known ());
  match Who.further_in who (Who.before who Fun.id) conn with conn -> conn | exception Fur.Missing -> not_there conn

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
  let live = List.filter (fun app -> app.live) apps in
  let asked = if live = [] then apps else live in
  if not (List.for_all (fun app -> Who.is_closed app.layout) asked) then endpoint
  else
    let is_socket conn = Paw.Conn.path conn <> Fennec_host.Livereload_page.endpoint && match Paw.Conn.req_header conn "upgrade" with Some it -> String.lowercase_ascii it = "websocket" | None -> false in
    let lets_in conn app =
      match Who.before app.layout Fun.id conn with _ -> true | exception (Fur.Forbidden _ | Fur.Missing) -> false
    in
    let refuse = inside (List.hd asked) Who.anybody Fun.id in
    Paw.use_matched (fun conn -> if is_socket conn && not (List.exists (lets_in conn) asked) then refuse conn else conn) endpoint

(* what the server says of everything, once the layout and before the page are asked *)
let guarded serve conn =
  let changes = match Paw.Conn.meth conn with GET | HEAD | OPTIONS -> false | _ -> true in
  Paw.Conn.with_current conn (fun () -> !Fennec_pulse_app.guard ~changes (Paw.Conn.path conn));
  serve conn

let who_of = function Drawn who | Page (who, _) | Address (who, _) -> who

(* further addresses of pages, each beside the page and in front of what its app has there *)
let with_also also apps =
  let find at =
    match List.find_map (fun app -> Option.map (fun page -> (app, page)) (List.assoc_opt at app.pages)) apps with
    | Some (_, Drawn _) -> invalid_arg (Printf.sprintf "~also: the page at %s is drawn by its app, which knows it at that address alone. A page with a `load` or a `submit` may have others." at)
    | Some found -> found
    | None -> invalid_arg (Printf.sprintf "~also: none of these apps has a page at %s. It is written as its file is: \"/orders/:id\"" at)
  in
  let others = List.map (fun (more, at) -> let app, page = find at in (app, (more, page))) also in
  List.map (fun app -> { app with pages = List.filter_map (fun (of_app, page) -> if of_app == app then Some page else None) others @ app.pages }) apps

let check_proofs app =
  List.iter
    (fun (pattern, page) ->
      if Who.lacks_a_proof ~layout:app.layout (who_of page) then
        invalid_arg
          (Printf.sprintf "the page at %s is `opened`, so nobody asks its layouts who that is, but one of them shows what its `access` has proved. Let the `view` of that layout take nothing, and ask \
                           Fennec.Accounts.me () in there, or move the page to where another layout stands around it." pattern))
    app.pages

(* A component says what it does when the program is loaded, so all of them are here before a server is made. *)
let components : (string * Who.t) list ref = ref []
let component name who = components := (name, who) :: List.remove_assoc name !components

let act_of_a_component ~login who actions conn =
  let does ~actions = Fennec_web.Form.does ~on:(`Any_page (part conn "action")) ~actions in
  match Who.before who (does ~actions) conn with
  | conn -> conn
  | exception Fur.Forbidden why -> (
    match login with
    | Some login when Fennec_accounts.Accounts.me ~conn () = None -> Fennec_web.Handler.redirect conn (Fur.Url.with_query login [ ("next", Fennec_web.Form.stands_on conn) ])
    | _ -> does ~actions:(fun _ -> [ (part conn "action", fun () -> raise (Fur.Forbidden why)) ]) conn)

let with_components apps endpoint =
  let login = List.find_map (fun app -> app.login) apps in
  let one endpoint (component, who) =
    match Who.actions who with
    | None -> endpoint
    | Some actions -> Paw.post ?body:(Who.body who) (Fennec_fur_handler.Action.address ~component ":action") (guarded (act_of_a_component ~login who actions)) endpoint
  in
  if List.for_all (fun app -> app.mount = None) apps then endpoint else List.fold_left one endpoint !components

(* Whether anything here is sent with a form. Where nothing is, there is no session, and so no secret that somebody would have to set. *)
let takes_forms apps =
  let acts who = Who.actions who <> None in
  let page = function _, Page _ -> true | _, Drawn who -> acts who | _, Address _ -> false in
  List.exists (fun app -> app.mount <> None && (app.login <> None || Who.is_closed app.layout || List.exists page app.pages)) apps
  || (List.exists (fun app -> app.mount <> None) apps && List.exists (fun (_, who) -> acts who) !components)

(* What the files of the program say that there is, and what has been shown of it. *)
let built : string list ref = ref []
let shown : string list ref = ref []
let somebody_signs_in = ref false
let signs_in () = !somebody_signs_in
let there_are names = built := names

let unseen () =
  let tell name = Printf.sprintf "web/apps/%s is shown nowhere. It goes into the list of an endpoint in server.ml: Fennec.endpoint \"%s\" [ Routes.%s ]" name name name in
  List.map tell (List.filter (fun name -> not (List.mem name !shown)) !built)

let%test "an app that no endpoint shows is told, with the line that shows it" =
  let was = (!built, !shown) in
  Fun.protect ~finally:(fun () -> built := fst was; shown := snd was) @@ fun () ->
  there_are [ "shop"; "office" ];
  shown := [ "shop" ];
  match unseen () with [ told ] -> Hunt_unit.contains told {|Fennec.endpoint "office" [ Routes.office ]|} | _ -> false

(* the app draws what is not there around whoever looks. What is sent is answered by {!App_error}, for an app answers nobody who sends *)
let is_looked_at conn = match Paw.Conn.meth conn with GET | HEAD -> true | _ -> false

let add ?head ?(also = []) apps endpoint =
  List.iter (fun app -> shown := app.name :: !shown) apps;
  List.iter check_proofs apps;
  if List.exists (fun app -> app.login <> None) apps then somebody_signs_in := true;
  let apps = with_also also apps in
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
  let address pattern { on; doc; takes; run } =
    let body = Option.map (fun bytes -> `Whole bytes) takes in
    (match on with "post" -> Paw.post ?body | "put" -> Paw.put ?body | "delete" -> Paw.delete ?body | "patch" -> Paw.patch ?body | _ -> Paw.get) ?doc pattern run
  in
  let login app = match app.login with None -> List.find_map (fun app -> app.login) apps | its_own -> its_own in
  let inside app who serve =
    let asked = Who.inside ~layout:app.layout ~login:(login app) who (guarded serve) in
    let lang () = Fennec_fur_handler.Drawing.aside app.lang in
    fun conn -> Translations.of_app conn lang; asked conn
  in
  let page app endpoint = function
    | pattern, Page (who, serve) ->
      let serve = Who.further_in who (serve pattern) in
      Paw.form ?body:(Who.body who) pattern (inside app who (fun conn ->
        match if Translations.is_there conn then serve conn else raise Fur.Missing with conn -> conn | exception Fur.Missing when is_looked_at conn -> not_there conn)) endpoint
    | pattern, Address (who, answers) ->
      List.fold_left (fun endpoint answer -> address pattern { answer with run = inside app who (Who.further_in who answer.run) } endpoint) endpoint answers
    (* it stands here only to come before a pattern that would take its address, and leaves the answer to its app *)
    | pattern, Drawn who -> (
      let ask = ask_of_drawn who in
      let endpoint = Paw.get pattern (inside app who (fun conn -> if Translations.is_there conn then ask conn else not_there conn)) endpoint in
      match Who.actions who with
      | None -> endpoint
      | Some actions -> Paw.post ?body:(Who.body who) pattern (inside app who (Who.further_in who (Who.before who (Fennec_web.Form.does ~on:`Its_page ~actions)))) endpoint)
  in
  let pages endpoint app = List.fold_left (page app) endpoint app.pages in
  let rest endpoint (app, (mount : Fur.Mount.t)) =
    let at = if mount.base = "" then "/" else mount.base in
    (* the layout stands around "not found" too, so that is no more open than the rest *)
    let closed = Paw.under [ at ] (inside app Who.anybody Fun.id) in
    let endpoint = if Who.is_closed app.layout then Paw.use (fun conn -> if Paw.Conn.get conn known = None then closed conn else conn) endpoint else endpoint in
    Paw.app ~at (Fur_ssr.handler ~styles:app.styles ?head_extra:head ~drawing:(fun app draw -> Fennec_fur_handler.Drawing.during (Fennec_web.Handler.by app) draw) ~mounts:[ or_missing mount ]) endpoint
  in
  let endpoint = match List.map fst drawn with [] -> endpoint | drawn -> sockets inside drawn endpoint in
  (* first the addresses of all of them: an app says of what is below its base that it is not there, and another one may have a page there *)
  List.fold_left rest (List.fold_left pages (with_components apps endpoint) apps) drawn

let%fixture seen = Drawn Who.anybody

let%fixture app ?(base = "") ?(static = true) ?(layout = Who.anybody) ?login name pages =
  let router = Fur.Router.make ~base ~not_found:(fun () () -> Fur.text ("not in " ^ name)) () in
  let router = List.fold_left (fun router (pattern, serve) -> match serve with
    | Drawn _ -> Fur.Router.page pattern (fun () () -> Fur.text (name ^ " shows " ^ Fur.pathname ())) router
    | _ -> Fur.Router.elsewhere pattern router) router pages in
  { name; layout; lang = (fun () -> None); login; wrong = None; styles = ""; live = not static; files = []; pages = List.map (fun (pattern, serve) -> ((if pattern = "/" && base <> "" then base else base ^ pattern), serve)) pages;
    mount = Some { base; root = (fun () () -> Fur.outlet ()); router; document = (fun ctx -> Fur.raw ctx.body); app = name; static } }

let%fixture on ?doc on run = { on; doc; takes = None; run }
let%fixture says text conn = Paw.Conn.text conn (text ^ part conn "id")
let%fixture serves text = Page (Who.anybody, fun _ -> says text)

let%fixture answer ?also apps =
  let handler = Paw.Endpoint.handler (add ?also apps (Paw.endpoint ())) in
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
  let api = { (app "api" [ ("/v1/orders/:id", Address (Who.anybody, [ on "get" (says "order ") ])) ]) with mount = None } in
  let alone = answer [ api ] and beside = answer [ app "shop" [ ("/", seen) ]; api ] in
  alone "/v1/orders/7" = (200, "order 7") && fst (alone "/x") = 0 && beside "/v1/orders/7" = (200, "order 7") && beside "/x" = (404, "<!doctype html>not in shop")

let%test "two apps at one place are told" = match add [ app "a" []; app "b" [] ] (Paw.endpoint ()) with _ -> false | exception Invalid_argument _ -> true

let%test "an address for machines answers the methods that it has, and the server can say which these are" =
  let apps = [ app "shop" [ ("/orders/:id", Address (Who.anybody, [ on "get" ~doc:"one order" (says "order "); on "delete" (says "gone ") ])); ("/:page", seen) ] ] in
  let answer = answer apps in
  answer "/orders/7" = (200, "order 7") && answer ~meth:DELETE "/orders/7" = (200, "gone 7") && fst (answer ~meth:POST "/orders/7") = 0
  && Paw.Endpoint.allowed_methods (add apps (Paw.endpoint ())) ~path:"/orders/7" = [ GET; DELETE ]

let%fixture guests_no () = Who.asks (fun conn -> if not (String.starts_with ~prefix:"me" (Paw.Conn.query_string conn)) then raise (Fur.Forbidden "Sign in first"))

let%test "a closed layout closes its pages, its forms, its addresses and what is not there; the way in is open" =
  let answer =
    answer
      [ app ~base:"/desk" ~layout:(guests_no ()) ~login:"/desk/login" "desk"
          [ ("/", seen); ("/login", Drawn (Who.opened Who.anybody)); ("/new", serves "form"); ("/feed", Address (Who.anybody, [ on "get" (says "feed") ])) ];
        app "front" [ ("/", seen) ] ]
  in
  List.for_all (fun path -> fst (answer path) = 302) [ "/desk"; "/desk/"; "//desk"; "/desk/new"; "/desk/feed"; "/desk/x"; "/desk/a/b" ]
  && fst (answer ~meth:POST "/desk/new") <> 200
  && answer "/desk/login" = (200, "<!doctype html>desk shows /desk/login") && answer "/" = (200, "<!doctype html>front shows /") && fst (answer "/x") = 404

let%test "a page has further addresses, with the same guards, and what cannot have one is told" =
  let app = app ~base:"/s" ~login:"/in" "shop" [ ("/", seen); ("/greet", Page (Who.asks (fun conn -> if part conn "id" = "me" then raise (Fur.Forbidden "no")), fun at conn -> says (at ^ " ") conn)); ("/:id", serves "record ") ] in
  let refused also = match add ~also [ app ] (Paw.endpoint ()) with _ -> "" | exception Invalid_argument why -> why in
  let guarded = { app with layout = guests_no () } in
  answer ~also:[ ("/hi/:id", "/s/greet") ] [ app ] "/hi/7" = (200, "/hi/:id 7") && answer ~also:[ ("/s/new", "/s/greet") ] [ app ] "/s/new" = (200, "/s/new ")
  && fst (answer ~also:[ ("/hi/:id", "/s/greet") ] [ guarded ] "/hi/7") = 302
  && Hunt_unit.contains (refused [ ("/x", "/nope") ]) "a page at /nope" && Hunt_unit.contains (refused [ ("/x", "/s") ]) "drawn by its app"

let%test "what a layout further in says is not there is the app's own page for that, whatever the page is; one that shows a proof has no open page" =
  let pack = Who.asks (fun conn -> if part conn "id" <> "sand" then raise Fur.Missing) in
  let below = Who.below [ pack ] in
  let app = app "shop" [ ("/p/:id", Drawn (below Who.anybody)); ("/p/:id/plan", Page (below Who.anybody, fun _ -> says "plan ")); ("/p/:id/feed", Address (below Who.anybody, [ on "get" (says "feed ") ])) ] in
  let answer = answer [ app ] in
  answer "/p/sand" = (200, "<!doctype html>shop shows /p/sand") && answer "/p/dune" = (404, "<!doctype html>not in shop")
  && answer "/p/sand/plan" = (200, "plan sand") && answer "/p/dune/plan" = (404, "<!doctype html>not in shop") 
  (* what is sent there is no wrong method, but not there either *)
  && (match answer ~meth:POST "/p/dune/plan" with _ -> false | exception Fur.Missing -> true)
  && answer "/p/sand/feed" = (200, "feed sand") && (match answer "/p/dune/feed" with _ -> false | exception Fur.Missing -> true)
  && (match add [ { app with pages = [ ("/p", Drawn (Who.opened (Who.below [ Who.shows pack ] Who.anybody))) ] } ] (Paw.endpoint ()) with _ -> false | exception Invalid_argument why -> Hunt_unit.contains why "is `opened`")

let%test "a component's action is asked itself on every page, and leads back there; a guest is sent to sign in and comes back to that page" =
  let was = !components in
  Fun.protect ~finally:(fun () -> components := was) @@ fun () ->
  let did = ref [] in
  let off conn = [ ("off", fun () -> did := Fennec_web.Form.part Sift.string conn "id" :: !did; Fennec_web.Form.stay ()) ] in
  component "bell" (Who.does off (guests_no ()));
  let handler = Paw.Endpoint.handler (add [ app ~login:"/in" "shop" [ ("/", seen); ("/teas", Drawn (Who.does off (guests_no ()))); ("/*", seen) ] ] (Paw.endpoint () |> Paw.use (Paw.Session.make ()))) in
  let post ?(meth = Paw.Http.POST) path query_string =
    match Paw.Conn.resp (handler (Paw.Conn.make (Paw.Http.make_request ~meth ~path ~query_string ~headers:[ ("referer", "https://x.org/teas?page=2") ] ()))) with
    | Some answer -> (answer.Paw.Http.status, Option.value (List.assoc_opt "location" (List.map (fun (k, v) -> (String.lowercase_ascii k, v)) answer.headers)) ~default:"")
    | None -> (0, "")
    | exception Fur.Missing -> (404, "")
  in
  post "/_do/bell/off" "id=1" = (303, "/in?next=%2Fteas%3Fpage%3D2") && !did = [] && post "/_do/bell/off" "me" = (303, "/teas?page=2") && List.length !did = 1
  && fst (post "/teas" "do=off") = 302 && List.length !did = 1 && post "/teas" "me&do=off" = (303, "/teas?page=2") && List.length !did = 2
  && fst (post "/" "me&do=off") = 0
  && post "/_do/bell/on" "me" = (404, "") && post "/_do/drum/off" "me" = (0, "")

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

let%test_unit "what the server says of everything is asked before each page, form and address, and a change is told from a look" =
  let was = !Fennec_pulse_app.guard in
  Fun.protect ~finally:(fun () -> Fennec_pulse_app.guard := was) @@ fun () ->
  let asked = ref [] in
  (Fennec_pulse_app.guard := fun ~changes at -> asked := (changes, at) :: !asked; if changes then raise (Fur.Forbidden "only a demonstration"));
  let done_ = ref 0 in
  let serve conn = incr done_; Paw.Conn.text conn "ok" in
  let endpoint = add [ app "shop" [ ("/order", Page (Who.anybody, fun _ -> serve)); ("/hook", Address (Who.anybody, [ on "post" (serve) ])) ] ] (Paw.endpoint ()) in
  let ask meth path = match Paw.Endpoint.handler endpoint (Paw.Conn.make (Paw.Http.make_request ~meth ~path ())) with _ -> "answered" | exception Fur.Forbidden why -> why in
  Hunt_unit.check_eq "a look" ~expected:"answered" ~got:(ask GET "/order");
  Hunt_unit.check_eq "a form" ~expected:"only a demonstration" ~got:(ask POST "/order");
  Hunt_unit.check_eq "an address" ~expected:"only a demonstration" ~got:(ask POST "/hook");
  Hunt_unit.check "nothing was done" (!done_ = 1 && List.rev !asked = [ (false, "/order"); (true, "/order"); (true, "/hook") ])
