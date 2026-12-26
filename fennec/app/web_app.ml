type page = Drawn | Page of Paw.t | Address of (string * string option * Paw.t) list
type t = { mount : Fur.Mount.t option; styles : string; pages : (string * page) list }

let part conn name = Option.value (Paw.Conn.path_param conn name) ~default:""

let add ?head apps endpoint =
  (* what is mounted deeper is asked first, or the one at / would say that it has no such page *)
  let deeper (_, (a : Fur.Mount.t)) (_, (b : Fur.Mount.t)) = compare (String.length b.base) (String.length a.base) in
  let drawn = List.stable_sort deeper (List.filter_map (fun app -> Option.map (fun mount -> (app.styles, mount)) app.mount) apps) in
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
  let page endpoint = function
    | pattern, Page serve -> Paw.form pattern serve endpoint
    | pattern, Address answers -> List.fold_left (fun endpoint answer -> address pattern answer endpoint) endpoint answers
    (* it stands here only to come before a pattern that would take its address, and leaves the answer to its app *)
    | pattern, Drawn -> Paw.get pattern (fun conn -> conn) endpoint
  in
  let pages endpoint app = List.fold_left page endpoint app.pages in
  let rest endpoint (styles, (mount : Fur.Mount.t)) =
    Paw.app ~at:(if mount.base = "" then "/" else mount.base) (Fur_ssr.handler ~styles ?head_extra:head ~mounts:[ mount ]) endpoint
  in
  (* first the addresses of all of them: an app says of what is below its base that it is not there, and another one may have a page there *)
  List.fold_left rest (List.fold_left pages endpoint apps) drawn

let%fixture app ?(base = "") name pages =
  let router = Fur.Router.make ~base ~not_found:(fun () () -> Fur.text ("not in " ^ name)) () in
  let router = List.fold_left (fun router (pattern, serve) -> match serve with
    | Drawn -> Fur.Router.page pattern (fun () () -> Fur.text (name ^ " shows " ^ Fur.pathname ())) router
    | _ -> Fur.Router.elsewhere pattern router) router pages in
  { styles = ""; pages = List.map (fun (pattern, serve) -> ((if pattern = "/" && base <> "" then base else base ^ pattern), serve)) pages;
    mount = Some { base; root = (fun () () -> Fur.outlet ()); router; document = (fun ctx -> Fur.raw ctx.body); app = name; static = true } }

let%fixture says text conn = Paw.Conn.text conn (text ^ part conn "id")
let%fixture serves text = Page (says text)

let%fixture answer apps =
  let handler = Paw.Endpoint.handler (add apps (Paw.endpoint ())) in
  fun ?(meth = Paw.Http.GET) path ->
    match Paw.Conn.resp (handler (Paw.Conn.make (Paw.Http.make_request ~meth ~path ()))) with
    | Some answer -> (answer.Paw.Http.status, answer.body)
    | None -> (0, "nobody answered")

let%test "each address has its own page, whichever kind the one behind it is" =
  let answer = answer [ app "shop" [ ("/", Drawn); ("/new", serves "form"); ("/about", Drawn); ("/:id", serves "record ") ] ] in
  answer "/" = (200, "<!doctype html>shop shows /") && answer "/about" = (200, "<!doctype html>shop shows /about") && answer "/new" = (200, "form")
  && answer ~meth:POST "/new" = (200, "form") && answer "/7" = (200, "record 7") && answer "/a/b" = (404, "<!doctype html>not in shop")

let%test "an app below another one has its addresses, in whatever order they are named" =
  let answer = answer [ app "front" [ ("/", Drawn) ]; app ~base:"/desk" "desk" [ ("/", Drawn); ("/:id", serves "record ") ] ] in
  answer "/desk" = (200, "<!doctype html>desk shows /desk") && answer "/desk/7" = (200, "record 7") && answer "/desk/a/b" = (404, "<!doctype html>not in desk")
  && answer "/x" = (404, "<!doctype html>not in front")

let%test "a page may be below the base of another app" =
  let answer = answer [ app ~base:"/p" "tool" [ ("/:pack", Drawn) ]; app "door" [ ("/p", serves "home"); ("/p/:id/settings", serves "settings of ") ] ] in
  answer "/p" = (200, "home") && answer "/p/7" = (200, "<!doctype html>tool shows /p/7") && answer "/p/7/settings" = (200, "settings of 7") && answer "/p/7/x" = (404, "<!doctype html>not in tool")

let%test "an app without pages stands beside others, and says nothing of what it does not have" =
  let api = { (app "api" [ ("/v1/orders/:id", Address [ ("get", None, says "order ") ]) ]) with mount = None } in
  let alone = answer [ api ] and beside = answer [ app "shop" [ ("/", Drawn) ]; api ] in
  alone "/v1/orders/7" = (200, "order 7") && fst (alone "/x") = 0 && beside "/v1/orders/7" = (200, "order 7") && beside "/x" = (404, "<!doctype html>not in shop")

let%test "two apps at one place are told" = match add [ app "a" []; app "b" [] ] (Paw.endpoint ()) with _ -> false | exception Invalid_argument _ -> true

let%test "an address for machines answers the methods that it has, and the server can say which these are" =
  let apps = [ app "shop" [ ("/orders/:id", Address [ ("get", Some "one order", says "order "); ("delete", None, says "gone ") ]); ("/:page", Drawn) ] ] in
  let answer = answer apps in
  answer "/orders/7" = (200, "order 7") && answer ~meth:DELETE "/orders/7" = (200, "gone 7") && fst (answer ~meth:POST "/orders/7") = 0
  && Paw.Endpoint.allowed_methods (add apps (Paw.endpoint ())) ~path:"/orders/7" = [ GET; DELETE ]
