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

let names side =
  let model = Model.read "." in
  write Facts.file (Facts.to_string (Facts.of_model model));
  write "shared.ml" (Glue.shared side model);
  write "paths.ml" (Glue.paths model);
  if side = On_the_server then begin
    write "frames.ml" (Glue.frames model);
    write "routes.made" (Glue.routes model);
    if model.langs <> [] then
      (* what is wrong in one of them is told by whoever makes it into code *)
      match Fennec_translating.Texts.read "texts" with
      | Ok texts -> List.iter (fun told -> prerr_endline (from_the_root told)) (Fennec_translating.Update.lacking texts)
      | Error _ -> ()
  end

let styles () =
  let wrong = ref false in
  let check ~file sheet =
    match Fennec_buildkit.Css.transform sheet with
    | (_ : string) -> ()
    | exception Failure what -> wrong := true; prerr_endline (Fennec_dev.Mistake.explain ~file what)
  in
  let tokens = if Sys.file_exists "web/theme.css" then Some "web/theme.css" else None in
  Fur_tools.Styles.write ~check ~in_pages:(fun file -> not (String.starts_with ~prefix:"web/emails/" file)) ?tokens ~into:"styles.ml" (List.filter Sys.file_exists [ "web" ]);
  if Sys.file_exists "web/emails" then
    (* a mail has its styles in each element, so whoever draws one has to know them *)
    Out_channel.with_open_gen [ Open_append; Open_text ] 0o644 "styles.ml" (fun file -> output_string file "\nlet () = Fur_email.install inline\n");
  if !wrong then exit 1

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
let entries () = List.iter (fun (name, text) -> write (name ^ ".entry.ml") text) (Glue.entries (Model.read "."))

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
