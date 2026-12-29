open Fennec_layout

let write = Fur_tools.Files.write

(* the folder of the app below that of its context *)
let below_the_context cwd =
  let rec from = function ("default" | "browser") :: below when not (List.mem "_build" below) -> below | _ :: rest -> from rest | [] -> [] in
  from (String.split_on_char '/' cwd)

(* dune names a file from the root of the workspace, and a rule may run some folders further in than the file it speaks of *)
let from_the_root ?(within = below_the_context (Sys.getcwd ())) told =
  let start = "File \"" in
  let k = String.length start in
  match String.index_from_opt told (min k (String.length told)) '"' with
  | Some stop when String.starts_with ~prefix:start told ->
    let up place = function ".." -> (match place with _ :: above -> above | [] -> []) | "." -> place | part -> part :: place in
    let file = List.fold_left up (List.rev within) (String.split_on_char '/' (String.sub told k (stop - k))) in
    start ^ String.concat "/" (List.rev file) ^ String.sub told stop (String.length told - stop)
  | _ -> told

let%test "a file is named from the root, wherever the rule runs that found something in it" =
  let within = [ "examples"; "shop"; "_side"; "texts"; "server" ] in
  from_the_root ~within "File \"../../../texts/de.po\", line 3:\nError: \"x\"" = "File \"examples/shop/texts/de.po\", line 3:\nError: \"x\"" && from_the_root ~within "no file" = "no file"

let names (side : Facts.side) model =
  [ (Facts.file, Facts.to_string (Facts.of_model model)); ("shared.ml", Glue.shared side model); ("paths.ml", Glue.paths model) ]
  @ if side = On_the_server then [ ("frames.ml", Glue.frames model); ("routes.ml", Glue.routes model); ("routes.mli", Glue.routes_interface model) ] else []

let write_all = List.iter (fun (file, text) -> write file text)

let write_names (side : Facts.side) =
  let tree = App_files.on_disk "." in
  let model = Model.of_tree tree in
  write_all (names side model);
  if side = In_the_browser then write Reached.file (Reached.unseen tree model);
  if side = On_the_server && model.langs <> [] then
    (* what is wrong in one of them is told by whoever makes it into code *)
    match Fennec_translating.Texts.read "texts" with
    | Ok texts -> List.iter (fun told -> prerr_endline (from_the_root told)) (Fennec_translating.Update.lacking texts)
    | Error _ -> ()

let wrong_in sheet = match Fennec_buildkit.Css.transform sheet with (_ : string) -> None | exception Failure what -> Some what

let styles ?(wrong_in = wrong_in) ?(within = "") (tree : App_files.t) =
  let wrong = ref [] in
  let check ~file sheet =
    let say what =
      let named = if within = "" then file else within ^ "/" ^ file in
      wrong := Mistake.explain ~file:named ~source:(App_files.text tree file) what :: !wrong
    in
    Option.iter say (wrong_in sheet)
  in
  let files = List.filter_map (fun file -> if List.mem (Filename.extension file) [ ".mlx"; ".ml" ] then Some (file, App_files.text tree file) else None) (App_files.files tree "web") in
  let text = Fur_tools.Styles.module_text ~check ~in_pages:(fun file -> not (String.starts_with ~prefix:"web/emails/" file)) ~is_page:(String.starts_with ~prefix:"web/apps/") ?tokens:(tree.read "web/theme.css") files in
  if !wrong <> [] then failwith (String.concat "\n" (List.rev !wrong));
  (* a mail has its styles in each element, so whoever draws one has to know them *)
  text ^ if tree.is_folder "web/emails" then "\nlet () = Fur_email.install inline\n" else ""

let write_styles () =
  match styles (App_files.on_disk ".") with
  | text -> write "styles.ml" text
  | exception Failure wrong -> prerr_endline wrong; exit 1

let%test "a wrong style is told with its line, wherever the app lies" =
  let told files = match Hunt_unit.with_files files (fun root -> styles ~within:"apps/shop" (App_files.on_disk root)) with _ -> "" | exception Failure why -> why in
  let is what = let said = told [ ("web/components/card.mlx", "let a = 1\n[%%style {css|\n.a { color red; }\n|css}]") ] in Hunt_unit.contains said what || (print_endline said; false) in
  is "File \"apps/shop/web/components/card.mlx\", line 3" && is "3 | .a { color red; }"

let%test "an island has no styles of a page that is called as a module it uses" =
  let styled css more = Printf.sprintf "%s\n[%%%%style {|%s|}]" more css in
  let made = Hunt_unit.with_files [ ("web/apps/main/moon.mlx", styled ".page{top:0}" ""); ("web/components/dial.mlx", styled ".dial{top:0}" "let island = Island.v __FILE__ codec make Moon.at") ] (fun root -> styles (App_files.on_disk root)) in
  Hunt_unit.contains made (Printf.sprintf "/*~dial %s*/" (Fur_tools.Styles.scope [ ".dial{top:0}" ]))

let private_files folder =
  let rec below path =
    let at = Filename.concat folder path in
    if not (Sys.file_exists at) then []
    else if Sys.is_directory at then List.concat_map (fun name -> below (if path = "" then name else path ^ "/" ^ name)) (List.sort compare (List.filter (fun name -> name.[0] <> '.') (Array.to_list (Sys.readdir at))))
    else [ path ]
  in
  let one path = Printf.sprintf "(%S, %S);\n" path (In_channel.with_open_bin (Filename.concat folder path) In_channel.input_all) in
  write "fennec_private.ml" ("let () = Fennec.Private.embed [\n" ^ String.concat "" (List.map one (below "")) ^ "]\n")

let%test "the files of private/ become OCaml, byte for byte" =
  Hunt_unit.with_files [ ("private/a b.csv", "1;\"2\"\r\n\000\255ü"); ("private/deep/x.md", "# x\n"); ("private/.DS_Store", "") ] @@ fun root ->
  Sys.chdir root;
  let made folder = private_files folder; In_channel.with_open_bin "fennec_private.ml" In_channel.input_all in
  made "private" = "let () = Fennec.Private.embed [\n(\"a b.csv\", \"1;\\\"2\\\"\\r\\n\\000\\255\\195\\188\");\n(\"deep/x.md\", \"# x\\n\");\n]\n" && made "nowhere" = "let () = Fennec.Private.embed [\n]\n"

let translations folder =
  match Fennec_translating.Texts.read folder with
  | Ok texts -> texts
  | Error why -> prerr_endline (from_the_root why); exit 1

let texts folder = write "fennec_translated.ml" (Fennec_translating.Texts.to_ocaml (translations folder))
let texts_in_pages folder = write "fennec_translated.ml" (if (translations folder).files = [] then "" else "let () = Fennec_texts_browser.start ()\n")

let page_texts name folder script =
  let script = if script = "" then None else Some (In_channel.with_open_bin script In_channel.input_all) in
  List.iter (fun (file : Fennec_translating.Texts.file) -> write (Printf.sprintf "%s.%s.texts.js" name file.lang) (Fennec_translating.Texts.to_js file ~script)) (translations folder).files

let bundles app = write "dune.inc" (Glue.bundles (Model.read app))

let place ~build cwd =
  let app = below_the_context cwd in
  let webroot = String.concat "/" (("browser" :: app) @ [ "webroot" ]) in
  if build <> "" then build ^ "/" ^ webroot else String.concat "" (List.map (fun _ -> "../") app) ^ "_build/" ^ webroot

let web_path build = write "web.path" (place ~build (Sys.getcwd ()))

let%test "the browser's side is found from the server's, in dune's build folder and in one of ours" =
  place ~build:"" "/w/_build/default" = "_build/browser/webroot"
  && place ~build:"" "/w/_build/default/examples/chat" = "../../_build/browser/examples/chat/webroot"
  && place ~build:"/w/_build/release.noindex" "/w/_build/release.noindex/default/examples/chat" = "/w/_build/release.noindex/browser/examples/chat/webroot"
  && place ~build:"" "/home/default/w/_build/default/a" = "../_build/browser/a/webroot"
