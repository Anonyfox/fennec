open Paw

(* what a hole is called makes no other address *)
let shape at = List.map (function Pattern.Name name -> Pattern.Name name | One _ -> One "" | Rest _ -> Rest "") Pattern.(steps (of_string at))
let holes at = List.filter_map (function Pattern.Name _ -> None | One hole | Rest hole -> Some hole) Pattern.(steps (of_string at))

let check apps (before, now) =
  let wrong format = Printf.ksprintf (fun why -> invalid_arg (Printf.sprintf "~moved: %s → %s: %s" before now why)) format in
  if String.starts_with ~prefix:"/" now then begin
    (match List.find_opt (fun hole -> not (List.mem hole (holes before))) (holes now) with
    | Some hole -> wrong "the new address has a `%s`, and the old one does not" hole
    | None -> ());
    if not (List.exists (fun (app : Web_app.t) -> List.exists (fun (at, _) -> shape at = shape now) app.pages) apps) then wrong "no page of this endpoint is at the new address"
  end
  else if not (List.exists (fun prefix -> String.starts_with ~prefix now) [ "https://"; "http://" ]) then wrong "an address begins with a slash, or with https://"

let add moved apps endpoint =
  List.iter (check apps) moved;
  let one endpoint (before, now) =
    let there = if String.starts_with ~prefix:"/" now then Pattern.(fun conn -> Fennec_translations.written (fill (of_string now) (Conn.path_params conn))) else Fun.const now in
    let go status conn = Conn.redirect ~status conn (match Conn.query_string conn with "" -> there conn | query -> there conn ^ "?" ^ query) in
    let sent = go 308 in
    endpoint |> Paw.get before (go 301) |> Paw.post before sent |> Paw.put before sent |> Paw.patch before sent |> Paw.delete before sent
  in
  List.fold_left one endpoint moved

let%fixture app pages : Web_app.t =
  { name = "shop"; mount = None; layout = Who.anybody; lang = (fun () -> None); login = None; wrong = None; styles = ""; live = false; files = []; pages = List.map (fun at -> (at, Web_app.Address (Who.anybody, []))) pages }

let%fixture goes moved ?(meth = Http.GET) ?(query_string = "") path =
  let endpoint = add moved [ app [ "/p/:product"; "/articles/*"; "/" ] ] (Paw.endpoint ()) in
  match Conn.resp (Endpoint.handler endpoint (Conn.make (Http.make_request ~meth ~path ~query_string ()))) with
  | Some answer -> Printf.sprintf "%d %s" answer.status (Option.value (Headers.get answer.headers "location") ~default:"")
  | None -> "nothing"

let%test "an old address leads to the new one, with its parts and its query" =
  let goes = goes [ ("/products/:id", "/p/:id"); ("/blog/*", "/articles/*"); ("/about", "https://dens.example/about") ] in
  goes "/products/a%20b" = "301 /p/a%20b" && goes "/blog/2026/12/fox" ~query_string:"page=2" = "301 /articles/2026/12/fox?page=2" && goes ~meth:POST "/products/7" = "308 /p/7"
  && goes "/about" = "301 https://dens.example/about" && goes "/p/7" = "nothing"

let%test "a new address that is none is told at the start" =
  let told moved why = match goes [ moved ] "/" with _ -> false | exception Invalid_argument said -> Hunt_unit.contains said why in
  told ("/x/:id", "/nowhere/:id") "no page of this endpoint" && told ("/x", "/p/:id") "has a `id`" && told ("/x", "p/7") "begins with a slash"
