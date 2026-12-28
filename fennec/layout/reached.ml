let file = "fennec.unseen"
let is_component = String.starts_with ~prefix:"web/components/"

(* A form and a page of a static app are HTML, but what a form sends has a type, which both sides know *)
let roots (tree : App_files.t) (model : Model.t) =
  let of_app (app : Model.app) =
    let path file = "web/apps/" ^ app.name ^ "/" ^ file in
    let is_drawn (page : Model.page) = match page.kind with Live -> true | Seen -> not app.static | Plain | Answered -> false in
    let pages = List.filter_map (fun (page : Model.page) -> if is_drawn page then Some (path page.file) else None) app.pages in
    let around = if app.static || not app.drawn then [] else List.filter (App_files.is_there tree) (List.map path ("layout.mlx" :: "not_found.mlx" :: List.concat_map (fun (page : Model.page) -> List.map (fun (layout : Model.layout) -> layout.within) page.layouts) app.pages)) in
    pages @ around
  in
  let is_on_both_sides (_, file) = List.exists (fun folder -> String.starts_with ~prefix:(folder ^ "/") file) [ "collections"; "lib"; "web/methods"; "web/publications" ] in
  let forms = List.concat_map (fun (app : Model.app) -> List.filter_map (fun (page : Model.page) -> if page.kind = Plain && not app.static then Some ("web/apps/" ^ app.name ^ "/" ^ page.file) else None) app.pages) model.apps in
  ( List.sort_uniq compare (List.concat_map of_app model.apps) @ List.filter_map (fun one -> if is_on_both_sides one then Some (snd one) else None) model.shared,
    forms )

let unseen (tree : App_files.t) (model : Model.t) =
  let components = Hashtbl.create 256 and reached = Hashtbl.create 256 in
  List.iter (fun (name, file) -> if is_component file then Hashtbl.add components name file) model.shared;
  let rec reach name =
    if Hashtbl.mem components name && not (Hashtbl.mem reached name) then begin
      Hashtbl.replace reached name ();
      List.iter of_file (Hashtbl.find_all components name)
    end
  and of_file file = List.iter reach (tree.names file) in
  let files, forms = roots tree model in
  List.iter of_file files;
  List.iter (fun file -> List.iter reach (Says.names_of_types (App_files.text tree file))) forms;
  List.iter reach model.islands;
  String.concat "" (List.filter_map (fun (name, file) -> if is_component file && not (Hashtbl.mem reached name) then Some (file ^ "\n") else None) model.shared)

let lines text = List.filter (( <> ) "") (String.split_on_char '\n' text)
let is_unseen text file = List.mem file (lines text)

let changed ~before ~now =
  let table text = let table = Hashtbl.create 64 in List.iter (fun line -> Hashtbl.replace table line ()) (lines text); table in
  let missing_in other = let there = table other in List.filter (fun line -> not (Hashtbl.mem there line)) in
  missing_in now (lines before) @ missing_in before (lines now)

let%fixture unseen_of files = Hunt_unit.with_files files @@ fun folder -> let tree = App_files.on_disk folder in lines (unseen tree (Model.of_tree tree))
let%fixture component name text = ("web/components/" ^ name ^ ".mlx", text)
let%fixture around ?(static = false) app = ("web/apps/" ^ app ^ "/layout.mlx", if static then "let static = true\nlet view = <Bar>{outlet ()}</Bar>" else "let view = <Bar>{outlet ()}</Bar>")

let%test "a static app has only its islands in the browser, with what they say" =
  unseen_of
    [ around ~static:true "press"; ("web/apps/press/index.mlx", "let view = <><Sky /><Oracle.island deck=(Deck.all) /></>"); component "bar" ""; component "sky" "let make () = Ahead.of_ 1"; component "deck" "";
      component "oracle" "let make () = <Cards.Row />\nlet island = Island.plain __FILE__ make"; component "cards" "let row = Suit.name"; ("web/components/suit.ml", ""); ("web/components/suit.mli", "") ]
  = [ "web/components/bar.mlx"; "web/components/deck.mlx"; "web/components/sky.mlx" ]

let%test "a live app has all that its pages show, and nothing of what only a form or nobody does" =
  unseen_of
    [ around "shop"; ("web/apps/shop/index.mlx", "let view = <Card />"); ("web/apps/shop/order.mlx", "type t = { kind : Kind.t }\nlet submit () t = ()\nlet view f = <Total />");
      ("web/apps/shop/one.mlx", "type t = int\nlet load () = 1\nlet view t = <Price />"); component "bar" "let make () = let open Mark in x"; component "mark" ""; component "card" "(* like <Total /> *)";
      component "total" ""; component "price" ""; component "left_over" ""; ("web/components/kind.ml", "") ]
  = [ "web/components/left_over.mlx"; "web/components/total.mlx" ]

let%test "who has come or gone" = changed ~before:"a\nb\n" ~now:"b\nc\n" = [ "a"; "c" ] && is_unseen "a\nb\n" "b" && not (is_unseen "" "")
