let all : (string * string) list ref = ref []
let embed files = all := List.sort compare files

(* what was meant: a letter or two off, or in another folder *)
let near name names =
  match String.spellcheck (fun one -> List.iter one names) name with
  | one :: _ -> Some one
  | [] -> List.find_opt (fun one -> Filename.basename one = Filename.basename name) names

let missing what name names =
  invalid_arg
    (Printf.sprintf "there is no %s private/%s%s" what name (match near name names with Some one -> Printf.sprintf ". There is private/%s" one | None -> ""))

let file name = match List.assoc_opt name !all with Some text -> text | None -> missing "file" name (List.map fst !all)

let rec folders_of path = match Filename.dirname path with "." -> [] | folder -> folder :: folders_of folder

let folder name =
  let start = if name = "" then "" else name ^ "/" in
  let below (path, text) =
    if String.starts_with ~prefix:start path then Some (String.sub path (String.length start) (String.length path - String.length start), text) else None
  in
  match List.filter_map below !all with
  | [] when name <> "" -> missing "folder" name (List.sort_uniq compare (List.concat_map (fun (path, _) -> folders_of path) !all))
  | files -> files

let%fixture among files f =
  let before = !all in
  embed files;
  Fun.protect ~finally:(fun () -> all := before) f

let%test "a file by its name, and all of a folder by theirs, with what lies deeper" =
  among [ ("articles/sand.md", "Sand"); ("prices.csv", "1;2"); ("articles/2026/dunes.md", "Dunes"); ("articles.txt", "") ] @@ fun () ->
  file "prices.csv" = "1;2" && folder "articles" = [ ("2026/dunes.md", "Dunes"); ("sand.md", "Sand") ] && List.length (folder "") = 4

let%test "what a visitor writes leads nowhere else" =
  among [ ("articles/sand.md", "Sand"); ("prompts/secret.md", "psst") ] @@ fun () ->
  let find name = List.assoc_opt name (folder "articles") in
  find "sand.md" = Some "Sand" && find "../prompts/secret.md" = None && find "" = None

let%test "a name that is not there says which one is" =
  among [ ("articles/sand.md", ""); ("prices.csv", "") ] @@ fun () ->
  let why f = match f () with _ -> "nothing" | exception Invalid_argument why -> why in
  why (fun () -> file "price.csv") = "there is no file private/price.csv. There is private/prices.csv"
  && why (fun () -> file "sand.md") = "there is no file private/sand.md. There is private/articles/sand.md"
  && why (fun () -> ignore (folder "article"); "") = "there is no folder private/article. There is private/articles"
  && why (fun () -> file "dunes.png") = "there is no file private/dunes.png"
