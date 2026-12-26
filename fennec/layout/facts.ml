type side = On_the_server | In_the_browser
type t = { side : side; static : string list; loaded : string list; submitted : string list; names : string list }

let file = "fennec.facts"

let of_model side (model : Model.t) =
  let path (app : Model.app) (page : Model.page) = app.name ^ "/" ^ page.file in
  let pages kind = List.concat_map (fun (app : Model.app) -> List.filter_map (fun page -> if page.Model.kind = kind then Some (path app page) else None) app.pages) model.apps in
  { side; static = List.filter_map (fun (app : Model.app) -> if app.static then Some app.name else None) model.apps;
    loaded = pages Loaded; submitted = pages Submitted; names = List.map fst (Model.covered model) }

let to_string t =
  let lines what = List.map (fun name -> what ^ " " ^ name) in
  let side = if t.side = In_the_browser then [ "browser" ] else [] in
  String.concat "\n" (side @ lines "static" t.static @ lines "loaded" t.loaded @ lines "submitted" t.submitted @ lines "name" t.names @ [ "" ])

let of_string text =
  let add t line =
    match String.split_on_char ' ' line with
    | [ "browser" ] -> { t with side = In_the_browser }
    | [ "static"; app ] -> { t with static = app :: t.static }
    | [ "loaded"; page ] -> { t with loaded = page :: t.loaded }
    | [ "submitted"; page ] -> { t with submitted = page :: t.submitted }
    | [ "name"; name ] -> { t with names = name :: t.names }
    | _ -> t
  in
  let t = List.fold_left add { side = On_the_server; static = []; loaded = []; submitted = []; names = [] } (String.split_on_char '\n' text) in
  { t with static = List.rev t.static; loaded = List.rev t.loaded; submitted = List.rev t.submitted; names = List.rev t.names }

let locate path =
  let rec up below folder =
    if Sys.file_exists (Filename.concat folder file) then Some (folder, below)
    else
      let above = Filename.dirname folder in
      if above = folder then None else up (Filename.basename folder :: below) above
  in
  up [ Filename.basename path ] (Filename.dirname path)

let agree t ~page ~loads ~submits =
  let same name said tree =
    if said = tree then Ok ()
    else if tree then Error (Printf.sprintf "write `let %s` at the beginning of a line, and nothing between the two words: it is read before the page is compiled" name)
    else Error (Printf.sprintf "a line begins with `let %s`, but the page has no such function: put something in front of the line, if it is a text" name)
  in
  match same "load" (List.mem page t.loaded) loads with Ok () when not loads -> same "submit" (List.mem page t.submitted) submits | told -> told

let%fixture facts files = of_model In_the_browser (Hunt_unit.with_files (("web/apps/shop/layout.mlx", "let static = true") :: files) Model.read)

let%test "they come back as they were written" =
  let facts =
    facts [ ("web/apps/shop/order.mlx", "let load conn = ()"); ("web/apps/shop/list/new.mlx", "let submit conn t = ()"); ("web/apps/shop/form.mlx", ""); ("collections/order.ml", "") ]
  in
  of_string (to_string facts) = facts
  && facts
     = { side = In_the_browser; static = [ "shop" ]; loaded = [ "shop/order.mlx" ]; submitted = [ "shop/list/new.mlx" ];
         names = [ "Form"; "List"; "Order" ] }

let%test "a file is of the nearest app above it" =
  Hunt_unit.with_files [ ("apps/shop/" ^ file, ""); ("apps/shop/web/apps/main/index.mlx", ""); ("apps/other.ml", "") ] @@ fun root ->
  locate (root ^ "/apps/shop/web/apps/main/index.mlx") = Some (root ^ "/apps/shop", [ "web"; "apps"; "main"; "index.mlx" ]) && locate (root ^ "/apps/other.ml") = None

let%test "what was read of the text and what the tree has must be the same" =
  let facts = facts [ ("web/apps/shop/order.mlx", "let load conn = ()") ] in
  let agree page = agree facts ~page:("shop/" ^ page) in
  agree "order.mlx" ~loads:true ~submits:false = Ok ()
  && agree "order.mlx" ~loads:true ~submits:true = Ok ()
  && agree "index.mlx" ~loads:false ~submits:false = Ok ()
  && Result.is_error (agree "order.mlx" ~loads:false ~submits:false)
  && Result.is_error (agree "index.mlx" ~loads:true ~submits:false)
  && Result.is_error (agree "index.mlx" ~loads:false ~submits:true)
