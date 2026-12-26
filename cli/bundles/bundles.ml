let script ~name ~boot ~libraries =
  Printf.sprintf
    "(rule\n (target %s.ml)\n (action (with-stdout-to %s.ml (echo %S))))\n\
     (executable\n (name %s)\n (modules %s)\n (modes js)\n (libraries %s)\n (flags (:standard -w -a)))\n"
    name name boot name name (String.concat " " libraries)

(* what a page needs that has its app with it *)
let live library = [ library; "fur.client"; "fennec.pulse.live.client.browser" ]

let build ~target ~deps ~options ~entry =
  Printf.sprintf "(rule\n (target %s)\n (deps %s)\n (action (run %%{bin:fennec} build %s--out-name %s -o . %%{project_root}/%s)))\n" target
    (String.concat " " (List.map (Printf.sprintf "(glob_files_rec %%{project_root}/%s)") deps))
    options target entry

let write into bundles = Out_channel.with_open_bin (Filename.concat into "dune.inc") (fun out -> List.iter (output_string out) bundles)

let folders path =
  let entries = Sys.readdir path in
  Array.sort compare entries;
  List.filter (fun name -> match Sys.is_directory (Filename.concat path name) with is -> is | exception Sys_error _ -> false) (Array.to_list entries)

let of_apps ?(components = "app_components_client") ~apps ~web ~into () =
  let names = folders apps in
  let islands = "fur_islands" in
  if List.mem islands names then failwith (Printf.sprintf "%s/%s: that is the name of the islands' bundle. Call the app something else." web islands);
  let of_islands =
    match Fur_tools.Islands.of_components (Filename.concat (Filename.dirname apps) "components") with
    | [] -> []
    | modules -> [ script ~name:islands ~boot:(Fur_tools.Islands.boot modules) ~libraries:[ components; "fur.client" ] ]
  in
  let of_app name =
    let path = Filename.concat apps name in
    (* the first of these files that the app has *)
    let entry files make =
      match List.find_opt (fun file -> Sys.file_exists (Filename.concat path file)) files with
      | Some file -> [ make (Printf.sprintf "%s/apps/%s/%s" web name file) ]
      | None -> []
    in
    let library = name ^ "_app_client" in
    let boot = Printf.sprintf "let () = Fur_csr.start [ %s.Routes.mount ]\n" (String.capitalize_ascii library) in
    (if Fur_tools.Routes.is_static path then [] else [ script ~name ~boot ~libraries:(live library) ])
    @ entry [ "main.css"; "main.scss" ] (fun entry -> build ~target:(name ^ ".css") ~deps:[ web ^ "/*.scss"; web ^ "/*.css" ] ~options:"" ~entry)
    @ entry [ "scripts/main.ts"; "scripts/main.js" ] (fun entry ->
          build ~target:(name ^ ".vendor.js") ~deps:[ Filename.dirname entry ^ "/*" ] ~options:"--format iife " ~entry)
  in
  write into (of_islands @ List.concat_map of_app names)

(* what is made of a folder with these files *)
let%fixture made files make =
  let root = Filename.temp_dir "fennec" "bundles" in
  let rec directory path = if not (Sys.file_exists path) then (directory (Filename.dirname path); Sys.mkdir path 0o755) in
  let write (file, text) =
    let file = Filename.concat root file in
    directory (Filename.dirname file);
    Out_channel.with_open_bin file (fun out -> output_string out text)
  in
  let rec remove path =
    if Sys.is_directory path then (Array.iter (fun entry -> remove (Filename.concat path entry)) (Sys.readdir path); Sys.rmdir path) else Sys.remove path
  in
  Fun.protect ~finally:(fun () -> remove root) @@ fun () ->
  List.iter write files;
  make (Filename.concat root) root;
  In_channel.with_open_bin (Filename.concat root "dune.inc") In_channel.input_all

let%fixture has text part =
  let n = String.length part in
  let rec at i = i + n <= String.length text && (String.sub text i n = part || at (i + 1)) in
  at 0

let%fixture apps files = made files (fun at into -> of_apps ~apps:(at "web/apps") ~web:"web" ~into ())

let%test "an app has its script, and a stylesheet and a vendor script if it has the files" =
  let made = apps [ ("web/apps/shop/main.mlx", ""); ("web/apps/shop/main.css", ""); ("web/apps/shop/scripts/main.ts", "") ] in
  has made "Shop_app_client.Routes.mount" && has made "(libraries shop_app_client fur.client fennec.pulse.live.client.browser)"
  && has made "(run %{bin:fennec} build --out-name shop.css -o . %{project_root}/web/apps/shop/main.css)"
  && has made "(deps (glob_files_rec %{project_root}/web/apps/shop/scripts/*))" && has made "--format iife --out-name shop.vendor.js"
  && not (has made "fur_islands")

let%test "a static app has only its islands" =
  let made =
    apps [ ("web/apps/press/main.mlx", "let base = \"\"\nlet static = true\n"); ("web/components/a/oracle.mlx", "let island = Island.v __FILE__ json make") ]
  in
  has made "Fur.Island.pack Oracle.island" && has made "(libraries app_components_client fur.client)" && not (has made "press")

let%test "no app takes the name of the islands' bundle" =
  match apps [ ("web/apps/fur_islands/main.mlx", "") ] with _ -> false | exception Failure _ -> true

let of_handlers ~folder ~library ~into =
  let bundle file =
    let source = In_channel.with_open_bin (Filename.concat folder file) In_channel.input_all in
    let loads line =
      String.starts_with ~prefix:"let load" line
      && (String.length line = 8 || match line.[8] with 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '\'' -> false | _ -> true)
    in
    let has_a_page = List.exists loads (String.split_on_char '\n' source) in
    let name = Filename.chop_suffix (Filename.basename file) ".mlx" in
    let boot = Printf.sprintf "let () = %s.%s.boot ()\n" (String.capitalize_ascii library) (String.capitalize_ascii name) in
    if has_a_page then Some (script ~name ~boot ~libraries:(live library)) else None
  in
  write into (List.filter_map bundle (Fur_tools.Files.mlx folder))

let%test "a handler has a script if it shows a page" =
  let files = [ ("h/deep/viewer.mlx", "let load conn = ()"); ("h/contact.mlx", "let loaded = 1\nlet submit conn = ()") ] in
  let made = made files (fun at into -> of_handlers ~folder:(at "h") ~library:"app_handlers_client" ~into) in
  has made "App_handlers_client.Viewer.boot ()" && not (has made "contact")
