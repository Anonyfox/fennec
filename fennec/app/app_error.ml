module Handler = Fennec_web.Handler
module Respond = Fennec_web.Respond
module Refusal = Fennec_fur_handler.Refusal

let of_what : Paw.Request_error.t -> Refusal.t = fun what ->
  let status = Paw.Request_error.status what in
  let failed = { Refusal.status; headers = []; why = Paw.Http.reason_phrase status; mistakes = [] } in
  match what with
  | Handler_exception (e, _) -> Option.value (Refusal.of_exn e) ~default:(if Web_root.is_dev then { failed with why = Printexc.to_string e } else failed)
  | _ -> failed

(* The app whose address it is: the one that has it, or else the one that the path is below. A program gets no page, and it says nothing of itself: so an address for
   machines gives one only to whoever names HTML. *)
let app_of apps conn =
  let route = Paw.Conn.route conn in
  let has (app : Web_app.t) = match route with Some route -> List.mem_assoc route app.pages | None -> false in
  let is_for_machines (app : Web_app.t) = match route with Some route -> List.mem route (Web_app.addresses app) | None -> app.mount = None in
  let base (app : Web_app.t) = match app.mount with Some mount -> mount.base | None -> "" in
  let below app = app.Web_app.mount <> None && (base app = "" || Paw.Path.covers (base app) (Paw.Conn.path conn)) in
  let deeper a b = compare (String.length (base b)) (String.length (base a)) in
  let app = match List.find_opt has apps with Some app -> Some app | None -> List.find_opt below (List.stable_sort deeper apps) in
  match app with
  | Some ({ mount = Some mount; _ } as app) when not (Respond.prefers_json conn || (is_for_machines app && not (Respond.names_html conn))) -> Some (app, mount)
  | _ -> None

let usual ~status ~why () () =
  let phrase = Fennec_texts.known (Paw.Http.reason_phrase status) in
  Fur.h "main" [ Fur.class_ "wrong" ]
    [ Fur.h "h1" [] [ Fur.text phrase ]; Fur.h "p" [] [ Fur.text (if why = phrase then Fennec_texts.known "This did not work. Please try again." else why) ];
      Fur.h "p" [] [ Fur.h "a" [ Fur.attr "href" "/" ] [ Fur.text (Fennec_texts.known "Back to the start") ] ] ]

let as_page (app : Web_app.t) (mount : Fur.Mount.t) conn (no : Refusal.t) =
  let page around =
    let frame = Handler.frame ~styles:app.styles ~template:mount.document ?around ?missing:(if around = None then Option.map (fun page () -> Fur.comp ~cid:"missing" page) (Fur.Router.not_found mount.router) else None) () in
    if no.status = 404 then Handler.answering frame conn (fun () -> raise Fur.Missing)
    else
      let wrong = Option.value app.wrong ~default:usual in
      Handler.answering frame conn (fun () -> Handler.instead ~status:no.status frame conn (fun () -> Fur.comp ~cid:"wrong" (wrong ~status:no.status ~why:(Fennec_texts.known no.why))))
  in
  match Who.before app.layout Fun.id conn with
  | _ -> ( try page (Some (Handler.around mount ~within:[] "/*")) with Eio.Cancel.Cancelled _ as e -> raise e | _ -> page None)
  | exception (Eio.Cancel.Cancelled _ as e) -> raise e
  | exception _ -> page None

let as_json conn (no : Refusal.t) = if no.mistakes = [] then Respond.error ~status:no.status conn no.why else Respond.errors conn no.mistakes

let answer apps conn what =
  let no = of_what what in
  let conn = match app_of apps conn with Some (app, mount) -> as_page app mount conn no | None -> as_json conn no in
  let answer = Option.get (Paw.Conn.resp conn) in
  { answer with headers = no.headers @ answer.headers }

let%fixture app ?(base = "") ?(layout = Who.anybody) ?(draws = true) ?wrong ?(live = false) name pages : Web_app.t =
  let router = List.fold_left (fun router (at, _) -> Fur.Router.elsewhere at router) (Fur.Router.make ~base ~not_found:(fun () () -> Fur.text ("not in " ^ name)) ()) pages in
  let mount = { Fur.Mount.base; root = (fun () () -> Fur.h "main" [] [ Fur.outlet () ]); router; document = (fun ctx -> Fur.raw ctx.body); app = name; static = not live } in
  { name; layout; lang = (fun () -> None); login = None; wrong; styles = ""; live; files = []; pages = List.map (fun (at, page) -> (base ^ at, page)) pages; mount = (if draws then Some mount else None) }

let%fixture fails e = Web_app.Page (Who.anybody, fun _ _ -> raise e)
let%fixture hook e = Web_app.Address (Who.anybody, [ { on = "get"; doc = None; takes = None; run = (fun _ -> raise e) } ])

let%fixture ask ?(headers = []) apps path =
  let answers = Paw.Endpoint.handler (Web_app.add apps (Paw.endpoint ())) in
  let conn = Paw.Conn.make (Paw.Http.make_request ~meth:GET ~headers ~path ()) in
  let what = match answers conn with _ -> Paw.Request_error.No_route (Paw.Conn.req conn) | exception e -> Handler_exception (e, Paw.Conn.req conn) in
  let { Paw.Http.status; body; headers } = answer apps conn what in
  (status, body, headers)

let%test_unit "a refusal is a page of its app, in its layout" =
  let wrong ~status ~why () () = Fur.text (Printf.sprintf "%d: %s" status why) in
  let apps = [ app "shop" ~wrong [ ("/pay", fails (Fur.Forbidden "Not yours")); ("/gone", fails Fur.Missing) ]; app "desk" ~base:"/desk" [ ("/x", fails (Fur.Forbidden "Not <yours>")) ] ] in
  let is path expected = let status, body, _ = ask apps path in Hunt_unit.check_eq path ~expected ~got:(Printf.sprintf "%d %s" status body) in
  is "/pay" "403 <!doctype html><main>403: Not yours</main>";
  is "/gone" "404 <!doctype html><main>not in shop</main>";
  is "/desk/x" {|403 <!doctype html><main><main class="wrong"><h1>Forbidden</h1><p>Not &lt;yours&gt;</p><p><a href="/">Back to the start</a></p></main></main>|}

let%test_unit "the layout is only for whom it lets in, and what fails in it is no reason to say nothing" =
  let wrong ~status ~why:_ () () = Fur.text (string_of_int status) in
  let layout = Who.asks (fun _ -> raise (Fur.Forbidden "staff only")) in
  let _, body, _ = ask [ app "desk" ~wrong ~layout [ ("/", fails Exit) ] ] "/" in
  Hunt_unit.check "without the layout" (body = "<!doctype html>403");
  let worse = app "desk" ~wrong [ ("/", fails (Fur.Forbidden "no")) ] in
  let worse = { worse with mount = Option.map (fun mount -> { mount with Fur.Mount.root = (fun () -> failwith "no database") }) worse.mount } in
  let _, body, _ = ask [ worse ] "/" in
  Hunt_unit.check "the layout fails" (body = "<!doctype html>403")

let%test_unit "a program is told in JSON: at an address for machines, in an app without pages, and where it asks for that" =
  let taken = Fennec_fur_handler.Refusal.Refused { status = 429; headers = [ ("retry-after", "3") ]; why = "slowly" } in
  let api = app "api" ~draws:false [ ("/v1/orders", hook taken); ("/v1/new", hook (Sift.Invalid [ Sift.err [ "name" ] "is required" ])) ] in
  let is ?headers apps path expected = let status, body, _ = ask ?headers apps path in Hunt_unit.check_eq path ~expected ~got:(Printf.sprintf "%d %s" status body) in
  is [ api ] "/v1/orders" {|429 {"error":"slowly","status":429}|};
  is [ api ] "/v1/none" {|404 {"error":"Not Found","status":404}|};
  is [ api ] "/v1/new" {|422 {"error":"validation failed","status":422,"form_errors":[],"field_errors":{"name":["is required"]}}|};
  let _, _, headers = ask [ api ] "/v1/orders" in
  Hunt_unit.check "with its headers" (List.assoc_opt "retry-after" headers = Some "3");
  let shop = app "shop" [ ("/feed.xml", hook taken); ("/pay", fails taken) ] in
  is [ shop ] "/feed.xml" {|429 {"error":"slowly","status":429}|};
  is [ shop ] ~headers:[ ("accept", "application/json") ] "/pay" {|429 {"error":"slowly","status":429}|};
  let _, body, _ = ask [ shop ] ~headers:[ ("accept", "text/html,*/*") ] "/feed.xml" in
  Hunt_unit.check "and a browser gets a page there" (Hunt_unit.contains body "<h1>Too Many Requests</h1>")
