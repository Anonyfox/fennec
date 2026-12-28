type file =
  | Shows of Who.t * Fur.Router.page
  | Serves of Who.t * (Fennec_web.Handler.around -> Paw.t)
  | Answers of Who.t * Web_app.answer list
  | Frames of Who.t * Fur.Router.page * (unit -> string option)
  | Explains of (status:int -> why:string -> Fur.Router.page)

type stands = Below of string * string | Asked of string | Apart

let all : (string, file) Hashtbl.t = Hashtbl.create 64
let here name file = Hashtbl.replace all name file

let is_not name what = invalid_arg (Printf.sprintf "web/apps/%s is not %s, and Routes takes it for one: `dune build` makes both anew" name what)
let find name = match Hashtbl.find_opt all name with Some file -> file | None -> is_not name "in the program"
let shown name = match find name with Shows (who, page) -> (who, page) | _ -> is_not name "drawn by its app"

(* the parameter of an address that says the language, as the folder [lang_/] makes it *)
let lang = "lang"

let before_the_language pattern =
  let rec go before = function [] -> None | part :: _ when part = ":" ^ lang -> Some (String.concat "/" (List.rev before)) | part :: rest -> go (part :: before) rest in
  go [] (String.split_on_char '/' pattern)

let app ?document ?(static = false) ?(langs = false) ?(to_its_language = false) ?login ?(styles = "") ?(live = false) ?(files = []) ~base name pages : Web_app.t =
  let within stands = List.filter_map (function Below (part, layout) -> Some (part, shown layout) | Asked _ | Apart -> None) stands in
  let pages = List.map (fun (pattern, file, stands) -> (pattern, find file, within stands, stands)) pages in
  let in_the_router router (pattern, file, within, stands) =
    match file with
    | Shows (_, page) ->
      let asked = List.find_map (function Asked part -> Some part | Below _ | Apart -> None) stands in
      Fur.Router.page ~apart:(List.mem Apart stands) ~within:(List.map (fun (part, (_, layout)) -> (part, layout)) within) ?asked pattern page router
    | _ -> Fur.Router.elsewhere pattern router
  in
  let of_its_own what = Hashtbl.find_opt all (name ^ "/" ^ what) in
  List.iter (fun (pattern, _, _, _) -> if langs then Option.iter Fennec_translations.have_a_language_below (before_the_language (base ^ pattern))) pages;
  let layout, root, says = match if document = None then None else Some (find (name ^ "/layout")) with None -> (Who.anybody, None, fun () -> None) | Some (Frames (who, root, lang)) -> (who, Some root, lang) | Some _ -> is_not (name ^ "/layout") "the layout of an app" in
  let mount =
    match (document, root) with
    | Some document, Some root ->
      let not_found = match of_its_own "not_found" with Some (Shows (_, page)) -> Some page | _ -> None in
      let router = Fur.Router.make ~base ~fixed:(if langs then [ lang ] else []) ?not_found () in
      let router = if to_its_language then Fur.Router.elsewhere "/" router else router in
      Some { Fur.Mount.base; root; app = name; static; document; router = List.fold_left in_the_router router pages }
    | _ -> None
  in
  let page (pattern, file, within, _) : string * Web_app.page =
    let below who = if within = [] then who else Who.below (List.map (fun (_, (who, _)) -> who) within) who in
    ( (if pattern = "/" && base <> "" then base else base ^ pattern),
      match (file, mount) with
      | Shows (who, _), _ -> Drawn (below who)
      | Answers (who, answers), _ -> Address (below who, answers)
      | Serves (who, serve), Some mount -> Page (below who, fun at -> serve (Fennec_web.Handler.around mount ~within:(List.map (fun (part, (_, layout)) -> (part, layout)) within) at))
      | (Serves _ | Frames _ | Explains _), _ -> is_not (name ^ pattern) "a page" )
  in
  let beginning : (string * Web_app.page) list =
    if to_its_language then [ ((if base = "" then "/" else base), Address (Who.anybody, [ { on = "get"; doc = None; takes = None; run = Fennec_translations.to_its_language (base ^ "/:" ^ lang) } ])) ] else []
  in
  { name; mount; layout; lang = says; login; wrong = (match of_its_own "error" with Some (Explains why) -> Some why | _ -> None); styles; live; files; pages = beginning @ List.map page pages }

let%fixture of_nobody () = app ~base:"" "t" [ ("/", "t/index", []) ]

let%test "each file is what it says that it is, wherever Routes has it" =
  let before = Hashtbl.copy all in
  Fun.protect ~finally:(fun () -> Hashtbl.reset all; Hashtbl.iter (Hashtbl.replace all) before) @@ fun () ->
  let shows text () () = Fur.text text in
  let around text () () = Fur.frag [ Fur.text (text ^ "("); Fur.outlet (); Fur.text ")" ] in
  let closed = Who.asks (fun conn -> if Paw.Conn.query_string conn <> "me" then raise Fur.Missing) in
  here "s/layout" (Frames (Who.anybody, around "shop", fun () -> Some "de"));
  here "s/not_found" (Shows (Who.anybody, shows "nothing"));
  here "s/index" (Shows (Who.anybody, shows "home"));
  here "s/p/pack_/layout" (Shows (closed, fun () () -> Fur.frag [ Fur.text "pack["; Fur.outlet ~within:"/p/:pack" (); Fur.text "]" ]));
  here "s/p/pack_/index" (Shows (Who.anybody, fun () () -> Fur.text (Fur.param_or "pack" "")));
  here "s/new" (Serves (Who.anybody, fun _ conn -> Paw.Conn.text conn "a form"));
  here "s/feed" (Answers (closed, [ { on = "get"; doc = None; takes = None; run = (fun conn -> Paw.Conn.text conn "feed") } ]));
  let of_pack = [ Below ("/p/:pack", "s/p/pack_/layout"); Asked "/p/:pack" ] in
  let app = app ~document:(fun ctx -> Fur.raw ctx.body) ~base:"/s" "s" [ ("/", "s/index", []); ("/new", "s/new", []); ("/feed", "s/feed", []); ("/p/:pack", "s/p/pack_/index", of_pack) ] in
  let handler = Paw.Endpoint.handler (Web_app.add [ app ] (Paw.endpoint ())) in
  let answer ?query path = match Paw.Conn.resp (handler (Paw.Conn.make (Paw.Http.make_request ~meth:GET ~path ?query_string:query ()))) with Some it -> (it.Paw.Http.status, it.body) | None -> (0, "") in
  let is path what = Hunt_unit.contains (snd (answer path)) what in
  app.lang () = Some "de" && List.map fst app.pages = [ "/s"; "/s/new"; "/s/feed"; "/s/p/:pack" ]
  && is "/s" "home" && is "/s/new" "a form" && fst (answer "/s/x") = 404 && is "/s/x" "nothing" && is "/s/p/sand" "nothing" && Hunt_unit.contains (snd (answer ~query:"me" "/s/p/sand")) "shop(pack[sand])"
  && (match of_nobody () with (_ : Web_app.t) -> false | exception Invalid_argument why -> Hunt_unit.contains why "web/apps/t/index is not in the program")
