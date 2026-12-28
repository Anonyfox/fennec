open Paw

let too_old _ =
  raise (Fennec_fur_handler.Refusal.Refused { status = 403; headers = []; why = "This page was open for too long to be sent. Go back, load it again, and send it once more." })

(* A page of somebody else can make a browser send something here, with our cookies. A form and a button bring a token that such a page does not
   have. An address for machines is asked by programs, which have none: there it is enough that the browser says where a request comes from, and
   one without cookies has nothing of anybody. *)
let from_our_pages ~forms apps =
  let by_origin = Same_origin.make () and by_token = if forms then Csrf.make ~deny:too_old () else Fun.id in
  let by_origin conn = if Conn.req_header conn "cookie" = None then conn else by_origin conn in
  let machines = Hashtbl.create 16 in
  List.iter (fun at -> Hashtbl.replace machines at ()) (List.concat_map Web_app.addresses apps);
  let is_for_machines conn = match Conn.route conn with Some at -> Hashtbl.mem machines at | None -> false in
  (* what is answered in front of the session, as a file is, has no token either *)
  fun conn -> if is_for_machines conn || not (Session.active conn) then by_origin conn else by_token conn

let make ?(hosts = [ "*" ]) ?(around = []) ?also ?(moved = []) ?pwa name (apps : Web_app.t list) =
  let forms = Web_app.takes_forms apps in
  Secret_addresses.among @@ List.concat_map Fennec_translations.as_written (List.concat_map (fun (app : Web_app.t) -> List.map fst app.pages) apps @ List.map fst (Option.value also ~default:[]) @ List.map fst moved);
  let is_a_page = function _, Web_app.(Drawn _ | Page _) -> true | _, Address _ -> false in
  Checkup.expect ~name ~hosts (List.concat_map (fun (app : Web_app.t) -> List.map fst (List.filter is_a_page app.pages)) apps);
  let installed pwa = Fennec_pwa.paw pwa ~is_dev:Web_root.is_dev ~file:Web_root.file ~precache:(List.concat_map (fun (app : Web_app.t) -> app.files) apps) in
  Paw.endpoint ~name ~hosts () |> Paw.read_paths Fennec_translations.read
  (* a load balancer asks every second, and nobody wants to read that *)
  |> Paw.pipe [ Health.make (); Logger.make (); Security_headers.make (); Fennec_translations.one_form ]
  |> Paw.pipe (Option.to_list (Option.map installed pwa))
  |> Paw.use (Web_root.paw ())
  (* after the files, so that none of them has a cookie. Who only looks gets none either *)
  |> Paw.pipe (if forms then [ Session.make () ] else [])
  |> Paw.use_matched (from_our_pages ~forms apps)
  |> Paw.use_matched (Fennec_translations.one_address ~moved:(fun pattern -> List.mem_assoc pattern moved))
  |> Paw.use_matched Fennec_translations.keep
  |> Paw.pipe around
  |> Paw.pipe (if List.exists (fun (app : Web_app.t) -> app.live) apps then [ Fennec_pulse_app.serve_ddp () ] else [])
  |> Moved.add moved apps
  |> Web_app.add ?head:(Option.map Fennec_pwa.head_html pwa) ?also apps
  |> Paw.on_error (App_error.answer apps)

let%fixture app ?(draws = true) ?(live = false) pages : Web_app.t =
  let router = Fur.Router.make ~not_found:(fun () () -> Fur.text "lost") () in
  { name = "shop"; layout = Who.anybody; lang = (fun () -> None); login = None; wrong = None; styles = ""; live; files = []; pages;
    mount = (if draws then Some { base = ""; root = (fun () () -> Fur.outlet ()); router; document = (fun ctx -> Fur.raw ctx.body); app = "shop"; static = not live } else None) }

let%fixture hook = ("/hooks/:from", Web_app.Address (Who.anybody, [ { on = "post"; doc = None; takes = None; run = (fun conn -> Paw.Conn.text conn "took it") } ]))
let%fixture form = ("/new", Web_app.Page (Who.anybody, fun _ conn -> Paw.Conn.text conn (Option.value (Paw.Csrf.token_opt conn) ~default:"no token")))

let%fixture ask endpoint =
  let handler = Paw.Endpoint.handler endpoint in
  fun ?(meth = Paw.Http.GET) ?(headers = []) ?(body = "") path ->
    let headers = if body = "" then headers else ("content-type", "application/x-www-form-urlencoded") :: headers in
    let conn = Paw.Conn.make (Paw.Http.make_request ~host:"den.example" ~meth ~headers ~body ~path ()) in
    let conn = try handler conn with e -> Paw.Conn.fail conn (Option.get (Paw.Endpoint.errors endpoint) conn (Handler_exception (e, Paw.Conn.req conn))) in
    Paw.Conn.apply_before_send conn (Option.value (Paw.Conn.resp conn) ~default:(Paw.Http.text ~status:404 "nobody"))

let%test_unit "a form is taken with its token only, and an address for machines from whoever is no page of somebody else" =
  let check = Hunt_unit.check in
  let ask = ask (make "web" [ app [ hook; form ] ]) in
  let page = ask "/new" in
  let cookie = List.hd (String.split_on_char ';' (Option.get (Paw.Headers.get page.headers "set-cookie"))) in
  let post headers ?body path = (ask ~meth:POST ~headers ?body path).Paw.Http.status in
  let token = "_csrf_token=" ^ Paw.Http.percent_encode page.body in
  check "with its token" (post [ ("cookie", cookie) ] ~body:token "/new" = 200);
  check "without" (post [ ("cookie", cookie) ] "/new" = 403 && post [] "/new" = 403);
  check "and says why" (Hunt_unit.contains (ask ~meth:POST ~headers:[ ("cookie", cookie) ] "/new").body "open for too long");
  let evil = [ ("sec-fetch-site", "cross-site"); ("origin", "https://evil.example") ] in
  check "a program" (post [] "/hooks/stripe" = 200 && post [ ("cookie", cookie) ] "/hooks/stripe" = 200);
  check "a page of ours" (post [ ("cookie", cookie); ("sec-fetch-site", "same-origin") ] "/hooks/stripe" = 200);
  check "a page of somebody else, with our cookies" (post (("cookie", cookie) :: evil) "/hooks/stripe" = 403);
  check "and with none" (post evil "/hooks/stripe" = 200)

let%test "who only looks has no cookie, a path has one form, and it says that it is there" =
  let ask = ask (make "web" [ app [ ("/", Drawn Who.anybody) ] ]) in
  Paw.Headers.get (ask "/").headers "set-cookie" = None && (ask "/healthz").status = 200 && (ask "//new/").status = 308
  && Paw.Headers.get (ask "/").headers "x-content-type-options" = Some "nosniff"

let%test "what is only for machines asks for no session, and is guarded all the same" =
  let ask = ask (make "api" [ app ~draws:false [ hook ] ]) in
  let post headers = (ask ~meth:POST ~headers "/hooks/x").Paw.Http.status in
  post [] = 200 && post [ ("cookie", "a=b"); ("sec-fetch-site", "cross-site") ] = 403

let%test "only what is live has a socket" =
  let upgrade = [ ("upgrade", "websocket"); ("connection", "Upgrade"); ("sec-websocket-version", "13"); ("sec-websocket-key", "dGhlIHNhbXBsZSBub25jZQ==") ] in
  let opens live =
    let conn = Paw.Endpoint.handler (make "web" [ app ~live [] ]) (Paw.Conn.make (Paw.Http.make_request ~meth:GET ~headers:upgrade ~path:"/websocket" ())) in
    Option.is_some (Paw.Conn.websocket conn)
  in
  opens true && not (opens false)

let%test_unit "a page below lang_/ is at the address that its language has for it, and only there" =
  Fennec_translations.have_a_language_below "";
  Fennec_translations.embed ~written_in:"en"
    [ ("de", Fun.const 0, "address\004zodiac\001sternzeichen\000address\004aries\001widder\000address\004about\001\xc3\xbcber uns") ];
  Fun.protect ~finally:(fun () -> Fennec_translations.embed ~written_in:"en" []) @@ fun () ->
  let get at says = (at, Web_app.Address (Who.anybody, [ { on = "get"; doc = None; takes = None; run = (fun conn -> Paw.Conn.with_current conn (fun () -> Paw.Conn.text conn (says conn))) } ])) in
  let sign = get "/:lang/zodiac/:sign" (fun conn -> String.concat " " (Option.get (Paw.Conn.path_param conn "sign") :: List.map snd (Fennec_translations.alternates conn))) in
  let about = get "/:lang/about" (fun _ -> Fennec_texts.here "en" ^ " " ^ Fur.Router.at "" "/:lang/about" [ ("lang", "de") ]) in
  let ask = ask (make "web" ~moved:[ ("/:lang/signs/:sign", "/:lang/zodiac/:sign") ] [ app [ sign; about ] ]) in
  let answer path = let it = ask path in match Paw.Headers.get it.headers "location" with Some to_ -> Printf.sprintf "%d %s" it.status to_ | None -> it.body in
  let is path expected = Hunt_unit.check_eq ~show:Fun.id path ~expected ~got:(answer path) in
  is "/de/sternzeichen/widder" "aries http://den.example/en/zodiac/aries http://den.example/de/sternzeichen/widder";
  is "/en/zodiac/aries" "aries http://den.example/en/zodiac/aries http://den.example/de/sternzeichen/widder";
  is "/de/zodiac/aries" "301 /de/sternzeichen/widder";
  is "/de/sternzeichen/widder/" "308 /de/sternzeichen/widder";
  is "/de/signs/aries" "301 /de/sternzeichen/widder";
  is "/de/%c3%bcber%20uns" "/en/about /de/%C3%BCber%20uns";
  is "/de/nowhere/widder" "<!doctype html>lost"
