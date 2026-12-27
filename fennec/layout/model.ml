module Routes = Fur_tools.Routes

type kind = Seen | Live | Plain | Answered
type layout = { part : string; within : string; asks : bool }
type page = { file : string; segments : Routes.segment list; kind : kind; asks : bool; layouts : layout list }

type app = {
  name : string;
  drawn : bool;
  base : string;
  static : bool;
  not_found : bool;
  error : bool;
  asked : (string * Proof.t) list;
  pages : page list;
  style : bool;
  script : string option;
}

type t = { shared : (string * string) list; apps : app list; theme : bool; icons : string list; islands : string list; langs : string list }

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
  (* a seed could not name what it stands in front of *)
  List.iter
    (fun file ->
      match Option.map (fun name -> (name, Hashtbl.find_opt seen name)) (module_of file) with
      | Some (name, Some other) -> failwith (Printf.sprintf "%s and %s are both `%s`, so the seed could not reach the other one: call it demo.ml, or %s_demo.ml" (inside file) other name (String.uncapitalize_ascii name))
      | _ -> ())
    (files (Filename.concat folder "seed"));
  List.sort_uniq compare all

let endings = [ "atom"; "csv"; "html"; "ics"; "js"; "json"; "md"; "pdf"; "png"; "rss"; "svg"; "txt"; "vcf"; "webmanifest"; "xml"; "zip" ]

(* An address for machines: feed_xml.ml is /feed.xml *)
let address app file =
  let folders, name = match List.rev (String.split_on_char '/' (Filename.chop_suffix file ".ml")) with name :: folders -> (List.rev folders, name) | [] -> ([], "") in
  let ending = List.find_opt (fun ending -> String.ends_with ~suffix:("_" ^ ending) name && String.length name > String.length ending + 1) endings in
  let last =
    match ending with
    | None -> if name = "index" then [] else [ Routes.segment name ]
    | Some ending -> (
      let whose = String.sub name 0 (String.length name - String.length ending - 1) in
      match Routes.segment whose with
      | Literal name -> [ Routes.Literal (name ^ "." ^ ending) ]
      | Param part | Rest part ->
        failwith
          (Printf.sprintf "web/apps/%s/%s: an ending belongs to a name, not to a part that changes. %s/file_%s.ml is /:%s/file.%s" app file
             (String.concat "/" (folders @ [ part ^ "_" ])) ending part ending))
  in
  { Routes.file; segments = List.map Routes.segment folders @ last }

let kind_of ~loads ~submits ~crosses = if submits then Plain else if not loads then Seen else if crosses then Live else Plain

(* no address, but what is shown where another one failed *)
let error = "error.mlx"

(* those that texts/ translates into; what is in the files is read by whoever needs it *)
let langs folder = List.filter_map (fun name -> if name.[0] <> '.' then Filename.chop_suffix_opt ~suffix:".po" name else None) (entries (Filename.concat folder "texts"))

let app folder name =
  let path = Filename.concat folder ("web/apps/" ^ name) in
  let source file = match Fur_tools.Files.read (Filename.concat path file) with source -> source | exception Sys_error _ -> "" in
  let layout = source "layout.mlx" in
  let kind file =
    if Filename.check_suffix file ".ml" then Answered else
    let source = source file in
    kind_of ~loads:(Says.has source ~name:"load") ~submits:(Says.has source ~name:"submit") ~crosses:(Says.defines_t source)
  in
  let there file = Sys.file_exists (Filename.concat path file) in
  let files = List.map (fun file -> String.sub file (String.length path + 1) (String.length file - String.length path - 1)) (files path) in
  let addresses = List.filter_map (fun file -> if Filename.check_suffix file ".ml" && module_of file <> None then Some (address name file) else None) files in
  List.iter
    (fun (page, what) ->
      match List.find_opt (fun file -> Filename.basename file = page && file <> page) files with
      | Some file -> failwith (Printf.sprintf "web/apps/%s/%s: an app has one page for %s, web/apps/%s/%s" name file what name page)
      | None -> ())
    [ ("not_found.mlx", "what is not there"); (error, "what goes wrong") ];
  let asks file = Says.has (source file) ~name:"access" in
  let page (page : Routes.page) =
    let layouts = List.map (fun (part, file) -> { part; within = file; asks = asks file }) (Routes.layouts files page.file) in
    { file = page.file; segments = page.segments; kind = kind page.file; asks = asks page.file; layouts }
  in
  let base = if Says.has layout ~name:"base" then Says.text layout ~name:"base" else Some "" in
  { name;
    drawn = there "layout.mlx";
    base =
      (match base with
      | Some base when base = "" || (base.[0] = '/' && not (String.ends_with ~suffix:"/" base)) -> base
      | _ -> failwith (Printf.sprintf "web/apps/%s/layout.mlx: write the base of the app as text, with the slash in front: let base = \"/shop\"" name));
    static = List.mem "let static = true" (List.map String.trim (List.filter (String.starts_with ~prefix:"let static") (String.split_on_char '\n' layout)));
    not_found = there "not_found.mlx";
    error = there error;
    asked =
      List.filter (fun file -> Filename.basename file = "layout.mlx") files
      |> List.sort (fun a b -> compare (String.length a, a) (String.length b, b))
      |> List.filter_map (fun file -> Option.map (fun (proof, _) -> (file, proof)) (Proof.of_source (source file)));
    pages = List.map page (Routes.in_order (List.filter (fun (page : Routes.page) -> page.file <> error) (Routes.pages path) @ addresses));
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

(* A name that Fennec knows, with a letter wrong. It would be somebody's own page or folder, and nobody would say why nothing happens. *)
let meant ~known ~there name = if List.mem name known then None else Place.meant (List.filter (fun one -> Filename.extension one = Filename.extension name && not (there one)) known) name

let refuse_misspelt folder =
  let there at name = Sys.file_exists (Filename.concat (Filename.concat folder at) name) in
  let folders ~known at =
    List.iter
      (fun name ->
        if is_folder (Filename.concat (Filename.concat folder at) name) then
          Option.iter
            (fun one -> failwith (Printf.sprintf "%s%s/: Fennec knows no such folder. Is it %s%s/?" at name at one))
            (meant ~known ~there:(fun _ -> false) name))
      (entries (Filename.concat folder at))
  in
  let files ~known at =
    List.iter
      (fun name ->
        Option.iter
          (fun one ->
            let word = Filename.remove_extension name in
            failwith
              (Printf.sprintf "%s%s: is it %s, which is not there?%s" at name one
                 (if Filename.check_suffix name ".mlx" && at <> "web/emails/" then Printf.sprintf " A page with this name is written as %s/index.mlx" word else "")))
          (if module_of name = None && Filename.check_suffix name ".mlx" || is_folder (Filename.concat (Filename.concat folder at) name) then None else meant ~known ~there:(there at) name))
      (entries (Filename.concat folder at))
  in
  folders ~known:[ "apps"; "components"; "methods"; "publications"; "emails" ] "web/";
  files ~known:[ "theme.css" ] "web/";
  files ~known:[ "layout.mlx" ] "web/emails/";
  List.iter
    (fun app -> files ~known:[ "layout.mlx"; "not_found.mlx"; error; "index.mlx"; "login.mlx"; "style.css"; "script.ts"; "script.js" ] ("web/apps/" ^ app ^ "/"))
    (List.filter (fun name -> is_folder (Filename.concat folder ("web/apps/" ^ name))) (entries (Filename.concat folder "web/apps")))

let read folder =
  refuse_misspelt folder;
  let apps = List.filter (fun name -> is_folder (Filename.concat folder ("web/apps/" ^ name)) && not (String.contains name '.')) (entries (Filename.concat folder "web/apps")) in
  List.iter
    (fun name ->
      moved folder name;
      if List.mem name [ "routes"; "fur_islands" ] then failwith (Printf.sprintf "web/apps/%s: that name is Fennec's. Call the app something else." name);
      let files = List.filter (fun file -> module_of file <> None) (files (Filename.concat folder ("web/apps/" ^ name))) in
      let for_machines = files <> [] && List.for_all (fun file -> Filename.check_suffix file ".ml") files in
      if not (for_machines || Sys.file_exists (Filename.concat folder ("web/apps/" ^ name ^ "/layout.mlx"))) then
        failwith (Printf.sprintf "web/apps/%s: an app has a layout.mlx, which stands around its pages: let view = <main>{outlet ()}</main>" name))
    apps;
  let mails = Filename.concat folder "web/emails" in
  if List.exists (fun file -> module_of file <> None) (files mails) && not (Sys.file_exists (Filename.concat mails "layout.mlx")) then
    failwith "web/emails: layout.mlx says who the mails are from, and what stands around them: let from = \"The Shop <orders@shop.example>\" and let view = <main>{outlet ()}</main>";
  { shared = shared folder;
    apps = List.map (app folder) apps;
    theme = Sys.file_exists (Filename.concat folder "web/theme.css");
    icons = List.filter (fun icon -> Sys.file_exists (Filename.concat folder ("public/" ^ icon))) [ "favicon.svg"; "favicon.ico"; "apple-touch-icon.png" ];
    islands = Fur_tools.Islands.of_components (Filename.concat folder "web/components");
    langs = langs folder }

let module_ app file = String.concat "." (List.map String.capitalize_ascii (app.name :: String.split_on_char '/' (Filename.remove_extension file)))

let name app file = app ^ "__" ^ String.concat "__" (String.split_on_char '/' (Filename.remove_extension file))

let covered model =
  let of_pages = List.concat_map (fun app -> List.concat_map (fun page -> String.split_on_char '.' (module_ app page.file)) app.pages) model.apps in
  let what name =
    if List.mem_assoc name model.shared then Some (name, name)
    else if List.mem name [ "Bson"; "Sift"; "Pulse"; "Form"; "Texts" ] then Some (name, "Fennec_names." ^ name)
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
      [ layout; ("web/apps/shop/index.mlx", "let view = <p/>"); ("web/apps/shop/cart/id_.mlx", "type t = int\nlet load () = ()\nlet view t = <p/>"); ("web/apps/shop/cart/new.mlx", "let load () = ()\nlet view n = <p/>");
        ("web/apps/shop/style.css", ""); ("collections/order.ml", ""); ("collections/order.pp.ml", ""); ("web/components/cards/card.mlx", "");
        ("web/theme.css", ""); ("public/favicon.svg", "") ]
  in
  match model.apps with
  | [ ({ name = "shop"; base = "/s"; static = true; style = true; script = None; _ } as shop) ] ->
    List.map (fun page -> (module_ shop page.file, page.kind)) shop.pages = [ ("Shop.Index", Seen); ("Shop.Cart.New", Plain); ("Shop.Cart.Id_", Live) ]
    && model.shared = [ ("Card", "web/components/cards/card.mlx"); ("Order", "collections/order.ml") ]
    && model.theme && model.icons = [ "favicon.svg" ]
  | _ -> false

let%test "a page knows the layouts between that of its app and itself, and an address for machines does too" =
  let shop = List.hd (model [ layout; ("web/apps/shop/p/pack_/layout.mlx", "let access ~pack = Access.mate pack\nlet view = outlet ()"); ("web/apps/shop/p/pack_/docs/layout.mlx", "let view = outlet ()");
                              ("web/apps/shop/p/pack_/docs/index.mlx", ""); ("web/apps/shop/p/pack_/feed.ml", ""); ("web/apps/shop/index.mlx", "") ]).apps in
  let pack = { part = "/p/:pack"; within = "p/pack_/layout.mlx"; asks = true } in
  List.map (fun page -> (page.file, page.layouts)) shop.pages
  = [ ("index.mlx", []); ("p/pack_/docs/index.mlx", [ pack; { part = "/p/:pack/docs"; within = "p/pack_/docs/layout.mlx"; asks = false } ]); ("p/pack_/feed.ml", [ pack ]) ]

let%test "an app without pages, or without anything, is one too" = model [ ("server.ml", "") ] = { shared = []; apps = []; theme = false; icons = []; islands = []; langs = [] }

let%test "an app that only machines use has no layout" =
  match (model [ ("web/apps/api/v1/orders/id_.ml", "") ]).apps with
  | [ { name = "api"; drawn = false; base = ""; pages = [ page ]; _ } ] -> Routes.pattern page.segments = "/v1/orders/:id"
  | _ -> false

let%test "what cannot work is told, with what to do" =
  List.for_all
    (fun (files, told) -> Hunt_unit.contains (refused files) told)
    [ ([ ("web/apps/shop/index.mlx", "") ], "an app has a layout.mlx"); ([ ("web/apps/shop/a.ml", ""); ("web/apps/shop/index.mlx", "") ], "an app has a layout.mlx");
      ([ ("web/apps/shop/style.css", "") ], "an app has a layout.mlx"); ([ layout; ("web/apps/shop/main.mlx", "") ], "belongs into layout.mlx");
      ([ ("web/apps/shop/layout.mlx", "let base = prefix") ], "write the base of the app as text"); ([ ("web/apps/shop/layout.mlx", "let base = \"shop\"") ], "with the slash in front");
      ([ layout; ("web/apps/shop/docs/not_found.mlx", "") ], "web/apps/shop/not_found.mlx"); ([ layout; ("web/apps/shop/docs/error.mlx", "") ], "web/apps/shop/error.mlx"); ([ ("lib/digest.ml", "") ], "OCaml's own"); ([ ("lib/routes.ml", "") ], "made of the files of an app");
      ([ ("lib/order.ml", ""); ("collections/order.ml", "") ], "collections/order.ml and lib/order.ml are both `Order`") ]

let%test "a name that Fennec knows, with a letter wrong" =
  List.for_all
    (fun (file, told) -> let why = refused [ layout; (file, "") ] in Hunt_unit.contains why told || (print_endline (file ^ ": " ^ why); false))
    [ ("web/component/card.mlx", "Is it web/components/?"); ("web/apps/shop/not_fond.mlx", "is it not_found.mlx");
      ("web/apps/shop/errors.mlx", "written as errors/index.mlx"); ("web/apps/shop/styles.css", "is it style.css"); ("web/themes.css", "is it theme.css"); ("web/emails/layot.mlx", "is it layout.mlx") ]
  && List.for_all
       (fun files -> refused (layout :: files) = "")
       [ [ ("web/apps/shop/error.mlx", ""); ("web/apps/shop/errors.mlx", "") ]; [ ("web/apps/shop/errors/index.mlx", "") ]; [ ("web/apps/shop/logout.mlx", ""); ("web/apps/shop/index.ml", "") ] ]

let%test "an interface belongs to its module" = refused [ ("lib/money.ml", ""); ("lib/money.mli", "") ] = ""

let%test "a file of OCaml in an app is an address for machines, and its ending is one of the address" =
  let app files = List.hd (model (layout :: List.map (fun file -> ("web/apps/shop/" ^ file, "")) files)).apps in
  List.map (fun page -> (Routes.pattern page.segments, page.kind)) (app [ "feed_xml.ml"; "feed_xml.mli"; "api/orders/id_.ml"; "api/index.ml"; "about_us.mlx"; "id_/calendar_ics.ml" ]).pages
  = [ ("/about-us", Seen); ("/api", Answered); ("/feed.xml", Answered); ("/api/orders/:id", Answered); ("/:id/calendar.ics", Answered) ]
  && Hunt_unit.contains (refused [ layout; ("web/apps/shop/a/id__ics.ml", "") ]) "a/id_/file_ics.ml is /:id/file.ics"
  && Hunt_unit.contains (refused [ layout; ("web/apps/shop/a.ml", ""); ("web/apps/shop/a.mlx", "") ]) "have the same path"
