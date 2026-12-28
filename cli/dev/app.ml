type t = { root : string; folder : string; home : string }

let server t = String.concat "/" ([ t.root; "_build/default" ] @ (if t.folder = "." then [] else [ t.folder ]) @ [ "server.bc" ])
let dev t = "@" ^ Filename.concat t.folder "dev"
let foundation t = "@@" ^ Filename.concat t.folder "foundation"

(* the apps in this folder. In an app there is no other one *)
let rec below folder =
  if App_dune.includes_it folder then [ folder ]
  else
    let is_source name = name <> "node_modules" && name.[0] <> '.' && name.[0] <> '_' in
    match Sys.readdir folder with
    | exception Sys_error _ -> []
    | names ->
      List.sort compare (List.filter is_source (Array.to_list names))
      |> List.map (Filename.concat folder) |> List.filter Sys.is_directory |> List.concat_map below

let rec around ~root folder =
  if App_dune.includes_it folder then Some folder else if folder = root || Filename.dirname folder = folder then None else around ~root (Filename.dirname folder)

(* those next to somebody who is in this folder: around it, or below the first one upwards that has any *)
let near ~root folder =
  let rec upwards folder = match below folder with [] when folder <> root -> upwards (Filename.dirname folder) | found -> found in
  match around ~root folder with Some app -> [ app ] | None -> upwards folder

(* a path as somebody in this folder writes it *)
let rec seen_from folder path =
  let inside = Filename.concat folder "" in
  if path = folder then "."
  else if String.starts_with ~prefix:inside path then String.sub path (String.length inside) (String.length path - String.length inside)
  else Filename.concat ".." (seen_from (Filename.dirname folder) path)

let%test "the way to an app that is beside this folder, or below it" =
  seen_from "/w/docs" "/w/examples/api" = "../examples/api" && seen_from "/w" "/w/examples/api" = "examples/api" && seen_from "/w/a" "/w/a" = "."
  && seen_from "/" "/w/a" = "w/a"

let%test "from any folder of an app it is that app, and from the folder of several it is all of them" =
  let app = "(include .fennec/app.dune)\n" in
  Hunt_unit.with_files
    [ ("apps/blog/dune", app); ("apps/blog/web/components/card.mlx", ""); ("apps/shop/dune", app); ("apps/_old/dune", app); ("tools/one/dune", app); ("docs/a.md", "");
      ("tools/lib/dune", "(library (name lib))") ]
  @@ fun root ->
  let from folder = List.map (seen_from root) (near ~root (if folder = "." then root else Filename.concat root folder)) in
  let all = [ "apps/blog"; "apps/shop"; "tools/one" ] in
  from "apps/blog" = [ "apps/blog" ] && from "apps/blog/web/components" = [ "apps/blog" ] && from "apps" = [ "apps/blog"; "apps/shop" ]
  && from "tools/lib" = [ "tools/one" ] && from "docs" = all && from "." = all

let%test "a project that is an app, and one that has none" =
  Hunt_unit.with_files [ ("dune", "(include .fennec/app.dune)\n"); ("web/index.mlx", "") ] (fun root -> near ~root (root ^ "/web") = [ root ])
  && Hunt_unit.with_files [ ("bin/dune", "(executable (name main))") ] (fun root -> near ~root (root ^ "/bin") = [])

let find () =
  Result.bind (Build_dir.here ()) @@ fun root ->
  match near ~root (Sys.getcwd ()) with
  | [ home ] -> (
    match Fennec_layout.Place.misspelt (List.filter (fun name -> Sys.is_directory (Filename.concat home name)) (Array.to_list (Sys.readdir home))) with
    | Some why -> Error why
    | None -> Ok { root; folder = seen_from root home; home })
  | [] ->
    Error
      (Printf.sprintf
         "there is no app in this project. An app's dune has the line (include %s), and `fennec new NAME` makes one."
         App_dune.path)
  | several ->
    Error (Printf.sprintf "there are %d apps here. Go into the folder of the one that you mean:\n%s" (List.length several)
             (String.concat "\n" (List.map (fun app -> "  cd " ^ seen_from (Sys.getcwd ()) app) several)))

let%test "the paths that follow from its folder" =
  let app = { root = "/w"; folder = "apps/blog"; home = "/w/apps/blog" } in
  server app = "/w/_build/default/apps/blog/server.bc" && dev app = "@apps/blog/dev" && dev { app with folder = "." } = "@./dev"
