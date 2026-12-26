type side = On_the_server | In_the_browser
type t = { static : string list; lost : string list; live : string list; plain : string list; names : string list }

let file = "fennec.facts"
let side_file = "fennec.side"
let side_of text = if String.trim text = "browser" then In_the_browser else On_the_server

let of_model (model : Model.t) =
  let path (app : Model.app) (page : Model.page) = app.name ^ "/" ^ page.file in
  let pages kind = List.concat_map (fun (app : Model.app) -> List.filter_map (fun page -> if page.Model.kind = kind then Some (path app page) else None) app.pages) model.apps in
  let apps which = List.filter_map (fun (app : Model.app) -> if which app then Some app.name else None) model.apps in
  { static = apps (fun app -> app.static); lost = apps (fun app -> app.not_found);
    live = pages Live; plain = pages Plain; names = List.map fst (Model.covered model) }

let to_string t =
  let lines what = List.map (fun name -> what ^ " " ^ name) in
  String.concat "\n" (lines "static" t.static @ lines "lost" t.lost @ lines "live" t.live @ lines "plain" t.plain @ lines "name" t.names @ [ "" ])

let of_string text =
  let add t line =
    match String.split_on_char ' ' line with
    | [ "static"; app ] -> { t with static = app :: t.static }
    | [ "lost"; app ] -> { t with lost = app :: t.lost }
    | [ "live"; page ] -> { t with live = page :: t.live }
    | [ "plain"; page ] -> { t with plain = page :: t.plain }
    | [ "name"; name ] -> { t with names = name :: t.names }
    | _ -> t
  in
  let t = List.fold_left add { static = []; lost = []; live = []; plain = []; names = [] } (String.split_on_char '\n' text) in
  { static = List.rev t.static; lost = List.rev t.lost; live = List.rev t.live; plain = List.rev t.plain; names = List.rev t.names }

let locate path =
  let rec up below folder =
    if Sys.file_exists (Filename.concat folder side_file) then Some (folder, below)
    else
      let above = Filename.dirname folder in
      if above = folder then None else up (Filename.basename folder :: below) above
  in
  up [ Filename.basename path ] (Filename.dirname path)

let agree t ~page ~loads ~submits ~crosses =
  let write what = Error (Printf.sprintf "write `%s` at the beginning of a line, and nothing between the two words: it is read before the page is compiled" what) in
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

let%test "they come back as they were written" =
  let facts =
    facts [ ("web/apps/shop/order.mlx", "type t = int\nlet load () = ()"); ("web/apps/shop/list/new.mlx", "let submit () t = ()"); ("web/apps/shop/form.mlx", ""); ("web/apps/shop/not_found.mlx", ""); ("collections/order.ml", "") ]
  in
  of_string (to_string facts) = facts
  && facts
     = { static = [ "shop" ]; lost = [ "shop" ]; live = [ "shop/order.mlx" ]; plain = [ "shop/list/new.mlx" ];
         names = [ "Form"; "List"; "Order" ] }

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
