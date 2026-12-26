open Fennec_layout
module Paths = Fur_tools.Routes

type row = { at : string; file : string; who : string; does : string; unproved : string list }

let read folder file = match Fur_tools.Files.read (Filename.concat folder file) with source -> source | exception Sys_error _ -> ""
let labelled = List.map (( ^ ) "~")

(* no longer than a line has room for, and never within a letter of several bytes *)
let shortened text =
  let rec whole at = if at > 0 && Char.code text.[at] land 0xC0 = 0x80 then whole (at - 1) else at in
  if String.length text <= 44 then text else String.sub text 0 (whole 43) ^ "…"

(* what is asked, from the outside in: what is asked twice is said once *)
let asks asked =
  let asked = List.fold_left (fun before ((proof : Proof.t), says) -> if proof.opened then [ (proof, says) ] else (proof, says) :: before) [] asked in
  let says = List.fold_left (fun said (_, says) -> if List.mem says said then said else says :: said) [] asked in
  (* where somebody is asked for, a layout that is for everybody says nothing *)
  List.filter (( <> ) "public") says

let who asked = match asks asked with [] -> "public" | says -> String.concat ", " (List.map shortened says)

let unproved asked parts = let asked = List.map fst asked in if Proof.by_role asked then [] else Proof.unproved asked parts

let in_app (app : Model.app) file = Printf.sprintf "web/apps/%s/%s" app.name file
let address (app : Model.app) (page : Model.page) = match Paths.pattern page.segments with "/" when app.base <> "" -> app.base | pattern -> app.base ^ pattern

(* all that is asked before a page, from the outside in *)
let asked_of folder (app : Model.app) (page : Model.page) =
  let asks file = Proof.of_source (read folder (in_app app file)) in
  let layouts = List.filter_map (fun (layout : Model.layout) -> asks layout.within) page.layouts in
  let outermost = if app.drawn then Option.to_list (asks "layout.mlx") else [] in
  outermost @ layouts @ Option.to_list (asks page.file)

let of_page folder (app : Model.app) (page : Model.page) =
  let source = read folder (in_app app page.file) and asked = asked_of folder app page in
  let parts = List.filter_map (function Paths.Literal _ -> None | Param part | Rest part -> Some part) page.segments in
  let says name = Says.has source ~name in
  let does =
    match page.kind with
    | Answered -> List.filter_map (fun verb -> if says verb then Some (String.uppercase_ascii verb) else None) [ "get"; "post"; "put"; "patch"; "delete" ]
    | Seen -> [ (if app.static then "html" else "live") ]
    | Live -> [ "load"; "live" ]
    | Plain -> List.filter says [ "load"; "submit" ]
  in
  { at = address app page; file = in_app app page.file; who = who asked; does = String.concat " " (does @ List.map fst (Says.actions source));
    (* what a page that its app draws shows comes from publications, which say themselves who may *)
    unproved = (if page.kind = Seen && not app.static then [] else unproved asked parts) }

let of_endpoint folder (model : Model.t) (endpoint : Endpoints.t) =
  let apps = List.filter_map (fun name -> List.find_opt (fun (app : Model.app) -> app.name = name) model.apps) endpoint.apps in
  let rows = List.concat_map (fun (app : Model.app) -> List.map (of_page folder app) app.pages) apps in
  let also (at, page) =
    match List.find_opt (fun row -> row.at = page) rows with
    | Some row -> { row with at; file = "as " ^ page; unproved = [] }
    | None -> { at; file = "as " ^ page; who = ""; does = ""; unproved = [] }
  in
  rows @ List.map also endpoint.also @ List.map (fun (at, now) -> { at; file = "moved to " ^ now; who = ""; does = ""; unproved = [] }) endpoint.moved

(* [room] of a [Room] *)
let is_an_id (model : Model.t) label =
  let stored = List.filter_map (fun (name, file) -> if String.starts_with ~prefix:"collections/" file then Some name else None) model.shared in
  List.mem label [ "id"; "slug" ] || List.exists (fun suffix -> String.ends_with ~suffix label) [ "_id"; "_slug" ] || List.mem (String.capitalize_ascii label) stored

let files folder path =
  match Sys.readdir (Filename.concat folder path) with
  | exception Sys_error _ -> []
  | names -> Array.sort compare names; List.filter_map (fun name -> if Filename.check_suffix name ".ml" || Filename.check_suffix name ".mlx" then Some (path ^ "/" ^ name) else None) (Array.to_list names)

let rec below folder path =
  let inner = match Sys.readdir (Filename.concat folder path) with exception Sys_error _ -> [||] | names -> Array.sort compare names; names in
  files folder path @ List.concat_map (fun name -> let path = path ^ "/" ^ name in if Sys.is_directory (Filename.concat folder path) then below folder path else []) (Array.to_list inner)

let name_of file = Filename.remove_extension (Filename.basename file)

let of_wire folder model ~name path =
  let row file =
    let source = read folder file in
    let asked = Option.to_list (Proof.of_source source) in
    Option.map
      (fun (labels, _) ->
        let judged = Says.has source ~name:"visible" in
        let ids = List.filter (is_an_id model) labels in
        let unproved = unproved asked ids in
        (* a query has all its conditions at once, so one of them that is proved holds the others *)
        let held = judged || (name = "query" && unproved <> ids) in
        { at = String.concat " " (name_of file :: labelled labels); file; who = who asked; does = (if judged then "visible" else "");
          unproved = (if held then [] else unproved) })
      (Says.function_ source ~name)
  in
  List.filter_map row (below folder path)

let of_components folder model =
  let rows file =
    let source = read folder file in
    let asked = Option.to_list (Proof.of_source source) in
    List.map
      (fun (action, labels) ->
        { at = String.concat " " ((name_of file ^ "." ^ action) :: labelled labels); file; who = who asked; does = ""; unproved = unproved asked (List.filter (is_an_id model) labels) })
      (Says.actions source)
  in
  List.concat_map rows (below folder "web/components")

let drawn tty rows =
  let wide of_ = List.fold_left (fun most row -> max most (Tty.visible_width (of_ row))) 0 rows in
  let filled width text = text ^ String.make (max 0 (width - Tty.visible_width text)) ' ' in
  let at = wide (fun row -> row.at) and file = wide (fun row -> row.file) and who_ = wide (fun row -> row.who) in
  let line row =
    let mark = if row.unproved = [] then "" else Tty.sgr tty "33" ("  ! " ^ String.concat " " (labelled row.unproved)) in
    let plain = Printf.sprintf "  %s  %s  %s  %s" (filled at row.at) (Tty.sgr tty "2" (filled file row.file)) (filled who_ row.who) row.does in
    let rec trimmed n = if n > 0 && plain.[n - 1] = ' ' then trimmed (n - 1) else String.sub plain 0 n in
    trimmed (String.length plain) ^ mark ^ "\n"
  in
  String.concat "" (List.map line rows)

let of_app tty folder =
  let model = Model.read folder in
  let endpoints = Endpoints.read (read folder "server.ml") in
  let section title rows = if rows = [] then [] else [ (title, rows) ] in
  let of_endpoint (endpoint : Endpoints.t) =
    let computed = List.map (fun label -> Printf.sprintf " (~%s is computed, so it is not here)" label) endpoint.computed in
    section (String.concat "" ((Tty.sgr tty "1" endpoint.name :: (if endpoint.hosts = [] then [] else [ "  " ^ String.concat ", " endpoint.hosts ])) @ computed)) (of_endpoint folder model endpoint)
  in
  let nowhere = List.filter (fun (app : Model.app) -> not (List.exists (fun (endpoint : Endpoints.t) -> List.mem app.name endpoint.apps) endpoints)) model.apps in
  let bold = Tty.sgr tty "1" in
  let sections =
    List.concat_map of_endpoint endpoints
    @ section (bold "in no endpoint") (List.concat_map (fun (app : Model.app) -> List.map (of_page folder app) app.pages) nowhere)
    @ section (bold "components") (of_components folder model)
    @ section (bold "methods") (of_wire folder model ~name:"call" "web/methods")
    @ section (bold "publications") (of_wire folder model ~name:"query" "web/publications")
  in
  let marked = List.exists (fun (_, rows) -> List.exists (fun row -> row.unproved <> []) rows) sections in
  String.concat "\n" (List.map (fun (title, rows) -> title ^ "\n" ^ drawn tty rows) sections)
  ^ if marked then "\n! No `access` looks at this, so whoever gets in may ask for anybody's, unless the file itself looks whose it is.\n" else ""

(* The pages that a live app draws are one script, and whoever may open one of them gets it. *)
let carried folder =
  let of_app (app : Model.app) =
    let pages = if app.static then [] else List.filter (fun (page : Model.page) -> page.kind = Seen) app.pages in
    let each = List.map (fun page -> (address app page, asked_of folder app page)) pages in
    let needs asked = List.filter (( <> ) "opened public") (asks asked) in
    let by_openness = List.stable_sort (fun (_, a) (_, b) -> List.compare_lengths (needs a) (needs b)) each in
    let of_page (at, asked) =
      let is_met (_, other) = List.for_all (fun says -> List.mem says (needs other)) (needs asked) in
      Option.map
        (fun (open_, other) -> Printf.sprintf "%s (%s): also whoever may open %s (%s)" at (who asked) open_ (who other))
        (List.find_opt (fun other -> not (is_met other)) by_openness)
    in
    List.filter_map of_page each
  in
  List.concat_map of_app (Model.read folder).apps

let%test_unit "a closed page of a live app is told of if somebody gets its code who may not open it" =
  let app ?(static = "") layout pages =
    ("web/apps/tool/layout.mlx", static ^ "let access = " ^ layout ^ "\nlet view = outlet ()") :: List.map (fun (file, access) -> ("web/apps/tool/" ^ file, access ^ "let view = text \"\"")) pages
  in
  let is what files expected = Hunt_unit.check_eq ~show:(String.concat "\n") what ~expected ~got:(Hunt_unit.with_files files carried) in
  let costs = ("costs.mlx", "let access = may Access.costs\n") and index = ("index.mlx", "") in
  is "one of them may open more than the other" (app "signed_in" [ index; costs ]) [ "/costs (signed_in, may Access.costs): also whoever may open / (signed_in)" ];
  is "all may open all" (app "signed_in" [ index; ("me.mlx", "") ]) [];
  is "one with a load has a script of its own" (app "signed_in" [ index; ("costs.mlx", snd costs ^ "type t = int\nlet load _ = render 1\n") ]) [];
  is "and a static app has none" (app ~static:"let static = true\n" "public" [ index; costs ]) [];
  is "an opened one lets everybody in" (app "signed_in" [ index; ("news.mlx", "let access = opened public\n") ]) [ "/ (signed_in): also whoever may open /news (opened public)" ]

let%fixture an_app =
  [ ("server.ml", {|let () = Fennec.serve [ Fennec.endpoint "web" ~hosts:[ "den.example" ] ~also:[ ("/hi", "/s/me") ] ~moved:[ ("/old", "/s") ] [ Routes.shop ] ]|});
    ("web/apps/shop/layout.mlx", "let base = \"/s\"\nlet access = signed_in\nlet view = outlet ()"); ("web/apps/shop/index.mlx", "let view = text \"\"");
    ("web/apps/shop/orders/id_.mlx", "let load me = render (Order.find id)\nlet view o = text o\nlet%action drop me = stay ()"); ("web/apps/shop/login.mlx", "let access = opened public\nlet submit () t = again []\nlet view () f = f");
    ("web/apps/shop/me.mlx", "let access = Access.adult\nlet load me = render me\nlet view o = text o"); ("web/apps/shop/feed.ml", "let access ~conn = Caller.by_key conn\nlet get ~conn () = conn");
    ("web/apps/lost/index.mlx", "let view = text \"\""); ("web/apps/lost/layout.mlx", "let access = public\nlet view = outlet ()"); ("collections/room.ml", "");
    ("web/components/bag.mlx", "let access = public\nlet%action add ~slug () = stay ()"); ("web/methods/leave.ml", "let access = signed_in\nlet call ~(room : string) ~(why : string) me : unit = ()");
    ("web/publications/howls.ml", "let access = signed_in\nlet query ~(room : string) = Howl.query ()\nlet visible me = []");
    ("web/publications/steps.ml", "let access ~room = Access.mate room\nlet query ~(room : string) ~(slug : string) = Step.query ()") ]

let%test_unit "each address stands there with its file, who may, and what it does" =
  let table = Hunt_unit.with_files an_app (of_app Tty.plain) in
  let lines = List.map (fun line -> String.concat " " (List.filter (( <> ) "") (String.split_on_char ' ' line))) (String.split_on_char '\n' table) in
  let there line = Hunt_unit.check (Printf.sprintf "%s\nin\n%s" line table) (List.mem line lines) in
  List.iter there
    [ "web den.example"; "/s web/apps/shop/index.mlx signed_in live"; "/s/orders/:id web/apps/shop/orders/id_.mlx signed_in load drop ! ~id"; "/s/login web/apps/shop/login.mlx opened public submit";
      "/s/me web/apps/shop/me.mlx signed_in, Access.adult load"; "/s/feed web/apps/shop/feed.ml signed_in, Caller.by_key conn GET"; "/hi as /s/me signed_in, Access.adult load"; "/old moved to /s"; "in no endpoint";
      "/ web/apps/lost/index.mlx public live"; "bag.add ~slug web/components/bag.mlx public"; "leave ~room ~why web/methods/leave.ml signed_in ! ~room"; "howls ~room web/publications/howls.ml signed_in visible"; "steps ~room ~slug web/publications/steps.ml Access.mate room" ]
