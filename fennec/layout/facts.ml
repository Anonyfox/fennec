type side = On_the_server | In_the_browser
type address = { app : string; name : string; base : string; pattern : string; holes : (string * string) list }

let addresses (model : Model.t) =
  let hole = function Fur_tools.Routes.Literal _ -> None | Param part as it -> Some (part, Fur_tools.Routes.name [ it ]) | Rest _ as it -> Some ("*", Fur_tools.Routes.name [ it ]) in
  let page (app : Model.app) (page : Model.page) =
    { app = String.capitalize_ascii app.name; name = Fur_tools.Routes.name page.segments; base = app.base; pattern = Fur_tools.Routes.pattern page.segments; holes = List.filter_map hole page.segments }
  in
  List.concat_map (fun (app : Model.app) -> List.map (page app) app.pages) model.apps

type t = { static : string list; live : string list; plain : string list; names : string list; asks : (string * Proof.t) list; addresses : address list }

let file = "fennec.facts"
let side_file = "fennec.side"
let side_of text = if String.trim text = "browser" then In_the_browser else On_the_server

let of_model (model : Model.t) =
  let path (app : Model.app) (page : Model.page) = app.name ^ "/" ^ page.file in
  let pages kind = List.concat_map (fun (app : Model.app) -> List.filter_map (fun page -> if page.Model.kind = kind then Some (path app page) else None) app.pages) model.apps in
  let apps which = List.filter_map (fun (app : Model.app) -> if which app then Some app.name else None) model.apps in
  { static = apps (fun app -> app.static); live = pages Live; plain = pages Plain; names = List.map fst (Model.covered model); asks = List.concat_map (fun (app : Model.app) -> List.map (fun (file, proof) -> (app.name ^ "/" ^ file, proof)) app.asked) model.apps; addresses = addresses model }

(* a base is text of the author's, which can have a space in it *)
let line_of { app; name; base; pattern; holes } = String.concat "\t" ("at" :: app :: name :: base :: pattern :: List.concat_map (fun (hole, value) -> [ hole; value ]) holes)

let to_string t =
  let lines what = List.map (fun name -> what ^ " " ^ name) in
  String.concat "\n" (lines "static" t.static @ lines "live" t.live @ lines "plain" t.plain @ lines "name" t.names @ List.map (fun (file, proof) -> Printf.sprintf "asks %s %s" file (Proof.to_string proof)) t.asks @ List.map line_of t.addresses @ [ "" ])

let address_of line =
  let rec pairs = function hole :: value :: rest -> (hole, value) :: pairs rest | _ -> [] in
  match String.split_on_char '\t' line with "at" :: app :: name :: base :: pattern :: holes -> Some { app; name; base; pattern; holes = pairs holes } | _ -> None

let of_string text =
  let add t line =
    match address_of line with
    | Some address -> { t with addresses = address :: t.addresses }
    | None ->
    match String.split_on_char ' ' line with
    | [ "static"; app ] -> { t with static = app :: t.static }
    | [ "live"; page ] -> { t with live = page :: t.live }
    | [ "plain"; page ] -> { t with plain = page :: t.plain }
    | [ "name"; name ] -> { t with names = name :: t.names }
    | "asks" :: file :: proof -> ( match Proof.of_string (String.concat " " proof) with Some proof -> { t with asks = (file, proof) :: t.asks } | None -> t)
    | _ -> t
  in
  let t = List.fold_left add { static = []; live = []; plain = []; names = []; asks = []; addresses = [] } (String.split_on_char '\n' text) in
  { static = List.rev t.static; live = List.rev t.live; plain = List.rev t.plain; names = List.rev t.names; asks = List.rev t.asks; addresses = List.rev t.addresses }

let locate path =
  let rec up below folder =
    if Sys.file_exists (Filename.concat folder side_file) then Some (folder, below)
    else
      let above = Filename.dirname folder in
      if above = folder then None else up (Filename.basename folder :: below) above
  in
  up [ Filename.basename path ] (Filename.dirname path)

let before t ~page =
  let folder file = String.sub file 0 (String.length file - String.length "layout.mlx") in
  List.filter_map (fun (file, proof) -> if file <> page && String.starts_with ~prefix:(folder file) page then Some proof else None) t.asks

let is_in text word =
  let n = String.length word and last = String.length text in
  let rec is_at at k = k = n || (String.unsafe_get text (at + k) = String.unsafe_get word k && is_at at (k + 1)) in
  let rec from at = at + n <= last && (is_at at 0 || from (at + 1)) in
  from 0

let about t ~page =
  let only list one = List.filter (( = ) one) list in
  let app = match String.index_opt page '/' with Some i -> String.sub page 0 i | None -> page in
  let around (file, _) = file = page || String.starts_with ~prefix:(String.sub file 0 (String.length file - String.length "layout.mlx")) page in
  to_string { t with static = only t.static app; live = only t.live page; plain = only t.plain page; asks = List.filter around t.asks; addresses = [] }

let concerns ~before ~now =
  let missing_in others = let there = Hashtbl.create 64 in List.iter (fun address -> Hashtbl.replace there address ()) others; List.filter (fun address -> not (Hashtbl.mem there address)) in
  let changed = missing_in now.addresses before.addresses @ missing_in before.addresses now.addresses in
  let names = List.sort_uniq compare (List.map (fun address -> address.name) changed) in
  let is_same = { before with addresses = [] } = { now with addresses = [] } in
  fun ~page ~text -> ((not is_same) && about before ~page <> about now ~page) || (names <> [] && let text = text () in List.exists (is_in text) names)

let agree t ~page ~loads ~submits ~crosses =
  let write what = Error (Printf.sprintf "write `%s` at the beginning of a line, and nothing but attributes between the two words: it is read before the page is compiled" what) in
  let no_such what = Error (Printf.sprintf "a line begins with `%s`, but the page has no such thing: put something in front of the line, if it is a text" what) in
  let read : Model.kind = if List.mem page t.live then Live else if List.mem page t.plain then Plain else Seen in
  match (Model.kind_of ~loads ~submits ~crosses, read) with
  | is, read when is = read -> Ok ()
  | Plain, _ when submits -> write "let submit"
  | (Live | Plain), Seen -> write "let load"
  | Live, _ -> write "type t"
  | Plain, _ -> no_such "type t"
  | _, Live -> no_such "let load"
  | _ -> no_such "let load` or `let submit"

let%fixture facts files = of_model (Hunt_unit.with_files (("web/apps/shop/layout.mlx", "let static = true") :: files) Model.read)

let%test "a page that comes concerns only itself, and what a layout asks all that is in it" =
  let few = [ ("web/apps/shop/a/x.mlx", "let load () = 1") ] in
  let before = facts few and more = facts (("web/apps/shop/b.mlx", "let submit () t = 1") :: few) and asked = facts (("web/apps/shop/a/layout.mlx", "let access = may read") :: few) in
  let same ?(text = "") page now = not (concerns ~before ~now ~page ~text:(Fun.const text)) in
  same "shop/a/x.mlx" more && (not (same "shop/a/x.mlx" more ~text:"<a href=(Paths.Shop.b ())>")) && same "shop/a/x.mlx" more ~text:"Paths.Shop.a_x" && (not (same "shop/b.mlx" more)) && (not (same "shop/a/x.mlx" asked)) && same "shop/c.mlx" asked

let%test "they come back as they were written" =
  let facts =
    facts [ ("web/apps/shop/order.mlx", "type t = int\nlet load () = ()"); ("web/apps/shop/list/new.mlx", "let submit () t = ()"); ("web/apps/shop/form.mlx", "");
        ("web/apps/shop/list/layout.mlx", "let access ~id = Access.own ~id"); ("collections/order.ml", "") ]
  in
  of_string (to_string facts) = facts
  && facts
     = { static = [ "shop" ]; live = [ "shop/order.mlx" ]; plain = [ "shop/list/new.mlx" ];
         names = [ "Form"; "List"; "Order" ]; asks = [ ("shop/list/layout.mlx", { who = Somebody; looks_at = [ "id" ]; opened = false }) ];
         addresses = [ { app = "Shop"; name = "form"; base = ""; pattern = "/form"; holes = [] }; { app = "Shop"; name = "order"; base = ""; pattern = "/order"; holes = [] }; { app = "Shop"; name = "list_new"; base = ""; pattern = "/list/new"; holes = [] } ] }
  && List.length (before facts ~page:"shop/list/new.mlx") = 1 && before facts ~page:"shop/order.mlx" = [] && before facts ~page:"shop/list/layout.mlx" = []

let%test "a file is of the nearest app above it" =
  Hunt_unit.with_files [ ("apps/shop/" ^ side_file, ""); ("apps/shop/web/apps/main/index.mlx", ""); ("apps/other.ml", "") ] @@ fun root ->
  locate (root ^ "/apps/shop/web/apps/main/index.mlx") = Some (root ^ "/apps/shop", [ "web"; "apps"; "main"; "index.mlx" ]) && locate (root ^ "/apps/other.ml") = None

let%test "what was read of the text and what the tree has must be the same" =
  let facts = facts [ ("web/apps/shop/order.mlx", "type t = int\nlet load () = ()"); ("web/apps/shop/new.mlx", "let submit () t = ()"); ("web/apps/shop/list.mlx", "let load () = ()") ] in
  let agree ?(loads = false) ?(submits = false) ?(crosses = false) page = match agree facts ~page:("shop/" ^ page) ~loads ~submits ~crosses with Ok () -> "" | Error why -> why in
  let told that why = Hunt_unit.contains why that in
  agree "order.mlx" ~loads:true ~crosses:true = "" && agree "new.mlx" ~submits:true = "" && agree "new.mlx" ~submits:true ~loads:true ~crosses:true = ""
  && agree "list.mlx" ~loads:true = "" && agree "index.mlx" = "" && agree "index.mlx" ~crosses:true = ""
  && told "write `let submit`" (agree "order.mlx" ~loads:true ~submits:true ~crosses:true) && told "write `let submit`" (agree "index.mlx" ~submits:true)
  && told "write `let load`" (agree "index.mlx" ~loads:true) && told "write `type t`" (agree "list.mlx" ~loads:true ~crosses:true)
  && told "begins with `type t`" (agree "order.mlx" ~loads:true) && told "begins with `let load`" (agree "order.mlx") && told "or `let submit`" (agree "new.mlx")
