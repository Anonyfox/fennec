module Routes = Fur_tools.Routes

type kind = Seen | Loaded | Submitted
type page = { file : string; segments : Routes.segment list; kind : kind }

type app = {
  name : string;
  base : string;
  static : bool;
  not_found : bool;
  pages : page list;
  style : bool;
  script : string option;
}

type t = { shared : (string * string) list; apps : app list; theme : bool; icons : string list; islands : string list }

let entries folder =
  match Sys.readdir folder with
  | exception Sys_error _ -> []
  | entries ->
    Array.sort compare entries;
    Array.to_list entries

let is_folder path = match Sys.is_directory path with is -> is | exception Sys_error _ -> false

(* What dune makes beside a source has a second dot in its name: [card.mlx.ml], [card.pp.ml]. *)
let module_of file =
  match String.split_on_char '.' (Filename.basename file) with [ name; ("ml" | "mlx") ] -> Some (String.capitalize_ascii name) | _ -> None

let rec files folder =
  List.concat_map
    (fun entry ->
      let path = Filename.concat folder entry in
      if String.contains entry '.' then [ path ] else if is_folder path then files path else [])
    (entries folder)

(* made by [fennec], and there without a word *)
let made = "App" :: "Pages" :: "Routes" :: "Server" :: List.map String.capitalize_ascii Place.made

(* [Stdlib]'s that an app uses every day. A module of that name would stand in front of them in all of its files. *)
let of_ocaml =
  [ "Array"; "Atomic"; "Buffer"; "Bytes"; "Char"; "Digest"; "Either"; "Filename"; "Float"; "Format"; "Fun"; "Hashtbl"; "In_channel"; "Int"; "Lazy";
    "List"; "Map"; "Mutex"; "Option"; "Out_channel"; "Printexc"; "Printf"; "Queue"; "Random"; "Result"; "Seq"; "Set"; "Stack"; "Stdlib"; "String"; "Sys";
    "Uchar"; "Unit" ]

let shared folder =
  let all = List.concat_map (fun part -> List.filter_map (fun file -> Option.map (fun m -> (m, file)) (module_of file)) (files (Filename.concat folder part))) Place.shared in
  let inside file = String.sub file (String.length folder + 1) (String.length file - String.length folder - 1) in
  let all = List.map (fun (name, file) -> (name, inside file)) all in
  let seen = Hashtbl.create 64 in
  List.iter
    (fun (name, file) ->
      let refuse whose = failwith (Printf.sprintf "%s: `%s` is %s. Say more in the name, as in %s_of_…" file name whose (String.uncapitalize_ascii name)) in
      if List.mem name made then refuse "made of the files of an app";
      if List.mem name of_ocaml then refuse "OCaml's own, and every file of this app would get yours instead";
      match Hashtbl.find_opt seen name with
      | Some other when Filename.remove_extension other <> Filename.remove_extension file ->
        failwith (Printf.sprintf "%s and %s are both `%s`. A name is there once in an app, so that everybody can say it without a path: rename one of them." other file name)
      | _ -> Hashtbl.replace seen name file)
    all;
  List.sort_uniq compare all

let app folder name =
  let path = Filename.concat folder ("web/apps/" ^ name) in
  let source file = match Fur_tools.Files.read (Filename.concat path file) with source -> source | exception Sys_error _ -> "" in
  let layout = source "layout.mlx" in
  let kind file =
    let source = source file in
    if Says.has source ~name:"load" then Loaded else if Says.has source ~name:"submit" then Submitted else Seen
  in
  let there file = Sys.file_exists (Filename.concat path file) in
  let base = if Says.has layout ~name:"base" then Says.text layout ~name:"base" else Some "" in
  { name;
    base =
      (match base with
      | Some base when base = "" || (base.[0] = '/' && not (String.ends_with ~suffix:"/" base)) -> base
      | _ -> failwith (Printf.sprintf "web/apps/%s/layout.mlx: write the base of the app as text, with the slash in front: let base = \"/shop\"" name));
    static = List.mem "let static = true" (List.map String.trim (List.filter (String.starts_with ~prefix:"let static") (String.split_on_char '\n' layout)));
    not_found = there "not_found.mlx";
    pages = List.map (fun (page : Routes.page) -> { file = page.file; segments = page.segments; kind = kind page.file }) (Routes.pages path);
    style = there "style.css";
    script = List.find_opt there [ "script.ts"; "script.js" ] }

(* so that an app that stood still in an earlier version of Fennec is told what became of a file *)
let moved folder name =
  List.iter
    (fun (file, instead) ->
      let path = Printf.sprintf "web/apps/%s/%s" name file in
      if Sys.file_exists (Filename.concat folder path) then failwith (Printf.sprintf "%s: %s" path instead))
    [ ("main.mlx", "what it says of the app belongs into layout.mlx: let base = \"/shop\", let static = true"); ("main.css", "the stylesheet of an app is style.css");
      ("main.scss", "the stylesheet of an app is style.css") ]

let read folder =
  let apps = List.filter (fun name -> is_folder (Filename.concat folder ("web/apps/" ^ name)) && not (String.contains name '.')) (entries (Filename.concat folder "web/apps")) in
  List.iter
    (fun name ->
      moved folder name;
      if List.mem name [ "routes"; "fur_islands" ] then failwith (Printf.sprintf "web/apps/%s: that name is Fennec's. Call the app something else." name);
      if not (Sys.file_exists (Filename.concat folder ("web/apps/" ^ name ^ "/layout.mlx"))) then
        failwith (Printf.sprintf "web/apps/%s: an app has a layout.mlx, which stands around its pages: let view = <main>{outlet ()}</main>" name))
    apps;
  { shared = shared folder;
    apps = List.map (app folder) apps;
    theme = Sys.file_exists (Filename.concat folder "web/theme.css");
    icons = List.filter (fun icon -> Sys.file_exists (Filename.concat folder ("public/" ^ icon))) [ "favicon.svg"; "favicon.ico"; "apple-touch-icon.png" ];
    islands = Fur_tools.Islands.of_components (Filename.concat folder "web/components") }

let module_ app page =
  String.concat "." (List.map String.capitalize_ascii (app.name :: String.split_on_char '/' (Filename.remove_extension page.file)))

let name app file = app ^ "__" ^ String.concat "__" (String.split_on_char '/' (Filename.remove_extension file))

let covered model =
  let of_pages = List.concat_map (fun app -> List.concat_map (fun page -> String.split_on_char '.' (module_ app page)) app.pages) model.apps in
  let what name =
    if List.mem_assoc name model.shared then Some (name, name)
    else if List.mem name [ "Bson"; "Sift"; "Pulse"; "Form" ] then Some (name, "Fennec_names." ^ name)
    else if List.mem name [ "Fur"; "Paw"; "Fennec" ] then Some (name, name)
    else if List.mem name of_ocaml then Some (name, "Stdlib." ^ name)
    else None
  in
  List.filter_map what (List.sort_uniq compare of_pages)

let%fixture model files = Hunt_unit.with_files files read
let%fixture refused files = match model files with _ -> "" | exception Failure why -> why
let%fixture layout = ("web/apps/shop/layout.mlx", "let base = \"/s\"\nlet static = true\nlet view = <main>{outlet ()}</main>")

let%test "an app is its folders" =
  let model =
    model
      [ layout; ("web/apps/shop/index.mlx", "let view = <p/>"); ("web/apps/shop/cart/id_.mlx", "let load conn = ()\nlet view t = <p/>");
        ("web/apps/shop/style.css", ""); ("collections/order.ml", ""); ("collections/order.pp.ml", ""); ("web/components/cards/card.mlx", "");
        ("web/theme.css", ""); ("public/favicon.svg", "") ]
  in
  match model.apps with
  | [ ({ name = "shop"; base = "/s"; static = true; style = true; script = None; _ } as shop) ] ->
    List.map (fun page -> (module_ shop page, page.kind)) shop.pages = [ ("Shop.Index", Seen); ("Shop.Cart.Id_", Loaded) ]
    && model.shared = [ ("Card", "web/components/cards/card.mlx"); ("Order", "collections/order.ml") ]
    && model.theme && model.icons = [ "favicon.svg" ]
  | _ -> false

let%test "an app without pages, or without anything, is one too" = model [ ("server.ml", "") ] = { shared = []; apps = []; theme = false; icons = []; islands = [] }

let%test "what cannot work is told, with what to do" =
  List.for_all
    (fun (files, told) -> Hunt_unit.contains (refused files) told)
    [ ([ ("web/apps/shop/index.mlx", "") ], "an app has a layout.mlx"); ([ layout; ("web/apps/shop/main.mlx", "") ], "belongs into layout.mlx");
      ([ ("web/apps/shop/layout.mlx", "let base = prefix") ], "write the base of the app as text"); ([ ("web/apps/shop/layout.mlx", "let base = \"shop\"") ], "with the slash in front");
      ([ ("lib/digest.ml", "") ], "OCaml's own"); ([ ("lib/routes.ml", "") ], "made of the files of an app");
      ([ ("lib/order.ml", ""); ("collections/order.ml", "") ], "collections/order.ml and lib/order.ml are both `Order`") ]

let%test "an interface belongs to its module" = refused [ ("lib/money.ml", ""); ("lib/money.mli", "") ] = ""
