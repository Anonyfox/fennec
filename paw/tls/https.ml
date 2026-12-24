(* How a server comes to its certificate, decided once for all that serve: one of its own, one that an authority gives, or for
   development one that it makes for itself. *)

type t = {
  certificate : string option -> Tls.Config.server option;
  proof : host:string -> token:string -> string option;
  keep : sw:Eio.Switch.t -> unit;
  ordered : bool; (* an authority looks at the port of plain HTTP *)
}

let from certificate = { certificate; proof = (fun ~host:_ ~token:_ -> None); keep = (fun ~sw:_ -> ()); ordered = false }
let certificate t = t.certificate
let keep ~sw t = t.keep ~sw

(* in one write, so that nothing of another line can come between *)
let tell line = prerr_string ("https: " ^ line ^ "\n"); flush stderr

(* ──── which certificate ──── *)

(* The names of the endpoints that a certificate can be ordered for, in their order, and those that lack something for it. What only
   this machine calls itself is none of them. *)
let names ~wildcards endpoints =
  let own host = host = "localhost" || String.ends_with ~suffix:".localhost" host in
  let add (names, without) host =
    match Host_pattern.of_string host with
    | Ok (Exact name) when not (own name || List.mem name names) -> (name :: names, without)
    | Ok (Suffix below) when own below -> (names, without)
    | Ok (Suffix below) -> if wildcards then (("*" ^ below) :: names, without) else (names, ("*" ^ below) :: without)
    | Ok (Exact _ | Any) | Error _ -> (names, without)
  in
  let names, without = List.fold_left add ([], []) (List.concat_map Endpoint.hosts endpoints) in
  (List.rev names, List.rev without)

let ordered acme ~net ~clock endpoints =
  let names, without = match Acme.domains acme with Some names -> (List.map Host_pattern.normalize names, []) | None -> names ~wildcards:(Acme.wildcards acme) endpoints in
  if names = [] && not (Acme.any_name acme) then
    Error "~acme orders certificates for the hosts of the endpoints, and none of them names one, such as Paw.endpoint ~hosts:[ \"example.com\" ]. FENNEC_ACME=0 does without, for a server behind a proxy that has the certificate"
  else begin
    if not (Acme.any_name acme) then List.iter (fun name -> tell (name ^ " gets no certificate: one for a wildcard needs a ~dns_provider (Acme.auto)")) without;
    let live certificates =
      { certificate = Certificates.certificate certificates; proof = Certificates.proof certificates; keep = (fun ~sw -> Certificates.keep ~sw certificates); ordered = true }
    in
    Result.map live (Acme.certificates acme ~net ~clock ~tell names)
  end

let choose ~dev ~net ~clock ?tls ?acme endpoints =
  let ( let* ) = Result.bind in
  let* order = Dev_proto.switch "FENNEC_ACME" in
  let* own = Dev_proto.switch "FENNEC_DEV_TLS" in
  match (acme, tls) with
  | Some acme, _ when Option.value order ~default:(not dev) -> Result.map Option.some (ordered acme ~net ~clock endpoints)
  | _, Some tls -> Ok (Some (from (fun _ -> Some tls)))
  | _, None when dev && own = Some true ->
    let hosts = List.concat_map Endpoint.hosts endpoints |> List.filter_map (fun host -> match Host_pattern.of_string host with Ok (Exact name) -> Some name | _ -> None) in
    let tls = Tls_termination.self_signed ~hosts:(List.sort_uniq compare ("localhost" :: hosts)) () in
    Ok (Some (from (fun _ -> Some tls)))
  | _, None -> Ok None

(* ──── the port of plain HTTP ──── *)

(* In development nobody comes there, unless an authority is to look. A host may want https at the usual port of plain HTTP, and then
   there is none for that. *)
let plain_port t ~dev ~https = Result.map (fun port -> if (t.ordered || not dev) && port <> https then Some port else None) (Listener.plain_port ())

let looked_for = "/.well-known/acme-challenge/"

(* Behind something that leads the usual ports to others, a visitor knows only the usual ones. Who names ours came to it directly, and
   finds the other one there too. *)
let onward ~plain ~https c =
  let asked = Option.value (Conn.req_header c "host") ~default:"" in
  let port = if String.ends_with ~suffix:(Printf.sprintf ":%d" plain) asked then Printf.sprintf ":%d" https else "" in
  let query = (Conn.req c).Http.query_string in
  "https://" ^ Conn.host c ^ port ^ Conn.path c ^ if query = "" then "" else "?" ^ query

let answer_plain t ~plain ~https : Pipeline.t =
 fun c ->
  let path = Conn.path c in
  if String.starts_with ~prefix:looked_for path then
    let start = String.length looked_for in
    match t.proof ~host:(Conn.host c) ~token:(String.sub path start (String.length path - start)) with
    | Some proof -> Conn.text c proof
    | None -> Conn.text c ~status:404 "no certificate is being ordered with this"
  else if Conn.host c = "" then Conn.text c ~status:400 "which host?"
  else Conn.redirect ~status:308 c (onward ~plain ~https c)

(* ──── tests ──── *)

let endpoint_ hosts = Endpoint.make ~name:"t" ~hosts ()

let%test "certificates are for the hosts that the endpoints name" =
  let endpoints = [ endpoint_ [ "example.com"; "www.example.com"; "*" ]; endpoint_ [ "app.localhost"; "localhost"; "Example.com"; "*.example.com" ] ] in
  names ~wildcards:false endpoints = ([ "example.com"; "www.example.com" ], [ "*.example.com" ])
  && names ~wildcards:true endpoints = ([ "example.com"; "www.example.com"; "*.example.com" ], [])

let%fixture with_env_ vars test =
  let before = List.map (fun (name, _) -> (name, Option.value (Sys.getenv_opt name) ~default:"")) vars in
  List.iter (fun (name, value) -> Unix.putenv name value) vars;
  Fun.protect ~finally:(fun () -> List.iter (fun (name, value) -> Unix.putenv name value) before) test

let%test_unit "in development nothing is ordered, and in production not without a name [budget 300ms: makes a certificate]" =
  Eio_main.run @@ fun env ->
  let net = Eio.Stdenv.net env and clock = Eio.Stdenv.clock env in
  let acme = Acme.auto ~store:(Cert_store.memory ()) () in
  let chosen ?tls ?(order = "") ?(own = "") ~dev hosts =
    with_env_ [ ("FENNEC_ACME", order); ("FENNEC_DEV_TLS", own) ] @@ fun () ->
    match choose ~dev ~net ~clock ?tls ~acme [ endpoint_ hosts ] with
    | Ok None -> "plain"
    | Ok (Some { ordered = true; _ }) -> "ordered"
    | Ok (Some _) -> "its own"
    | Error why -> why
  in
  let own = Tls_termination.self_signed () and named = [ "example.com" ] in
  let is what expected got = Hunt_unit.check_eq what ~expected ~got in
  is "in development" "plain" (chosen ~dev:true named);
  is "in development, forced" "ordered" (chosen ~dev:true ~order:"1" named);
  is "in development, one that it makes for itself" "its own" (chosen ~dev:true ~own:"1" named);
  is "in production" "ordered" (chosen ~dev:false ~tls:own named);
  is "in production, behind a proxy" "plain" (chosen ~dev:false ~order:"0" named);
  is "in production, without a name" "~acme orders certificates" (String.sub (chosen ~dev:false [ "*" ]) 0 25);
  is "what cannot be understood" {|FENNEC_ACME is "of course", and it can be 1 or 0|} (chosen ~dev:false ~order:"of course" named)

let%test "plain HTTP has a port beside https in production, and in development only when an authority looks there" =
  let own = from (fun _ -> None) in
  let at port t ~dev ~https = with_env_ [ ("FENNEC_HTTP_PORT", port) ] (fun () -> plain_port t ~dev ~https) in
  at "" own ~dev:false ~https:443 = Ok (Some 80)
  && at "8080" own ~dev:false ~https:443 = Ok (Some 8080)
  && at "" own ~dev:false ~https:80 = Ok None
  && at "" own ~dev:true ~https:4000 = Ok None
  && at "" { own with ordered = true } ~dev:true ~https:4000 = Ok (Some 80)
  && at "eighty" own ~dev:false ~https:443 = Error {|FENNEC_HTTP_PORT is "eighty", and a port is a number from 1 to 65535|}

let%test_unit "plain HTTP: who proves a name is answered, and everybody else sent to https as they came" =
  let t = { (from (fun _ -> None)) with proof = (fun ~host ~token -> if host = "example.com" && token = "abc" then Some "abc.thumb" else None) } in
  let answer ?(meth = Http.GET) ?(headers = []) ?(host = "example.com") target =
    let _, path, query_string = Http.split_target target in
    match Conn.resp (answer_plain t ~plain:8080 ~https:8443 (Conn.make (Http.make_request ~meth ~headers ~host ~path ~query_string ()))) with
    | Some { status; headers; body } -> (status, Option.value (Headers.get headers "location") ~default:body)
    | None -> (0, "")
  in
  Hunt_unit.check "the proof" (answer "/.well-known/acme-challenge/abc" = (200, "abc.thumb"));
  Hunt_unit.check "of no other token or host" (fst (answer "/.well-known/acme-challenge/ab") = 404 && fst (answer ~host:"other.com" "/.well-known/acme-challenge/abc") = 404);
  Hunt_unit.check "a page, with all that was asked, and a form with its method" (answer ~meth:Http.POST "/a/b?c=1&d=2" = (308, "https://example.com/a/b?c=1&d=2"));
  Hunt_unit.check "at a port of its own" (answer ~headers:[ ("Host", "example.com:8080") ] "/" = (308, "https://example.com:8443/"));
  Hunt_unit.check "somebody who names no host" (fst (answer ~host:"" "/") = 400)
