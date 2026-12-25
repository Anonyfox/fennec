type segment = Literal of string | Param of string | Rest of string
type page = { file : string; segments : segment list }

(* the underscores make a parameter a name that a module can have *)
let segment name =
  let without n = String.sub name 0 (String.length name - n) in
  if String.ends_with ~suffix:"__" name && String.length name > 2 then Rest (without 2)
  else if String.ends_with ~suffix:"_" name && String.length name > 1 then Param (without 1)
  else Literal name

let segments file =
  if file = "main.mlx" || file = "layout.mlx" || not (Filename.check_suffix file ".mlx") then None
  else
    match List.rev (String.split_on_char '/' (Filename.chop_suffix file ".mlx")) with
    | "index" :: folders -> Some (List.rev_map segment folders)
    | names -> Some (List.rev_map segment names)

let pattern segments = "/" ^ String.concat "/" (List.map (function Literal s -> s | Param p -> ":" ^ p | Rest _ -> "*") segments)

let keywords =
  [ "and"; "as"; "assert"; "asr"; "begin"; "class"; "constraint"; "do"; "done"; "downto"; "else"; "end"; "exception"; "external"; "false"; "for";
    "fun"; "function"; "functor"; "if"; "in"; "include"; "inherit"; "initializer"; "land"; "lazy"; "let"; "lor"; "lsl"; "lsr"; "lxor"; "match";
    "method"; "mod"; "module"; "mutable"; "new"; "nonrec"; "object"; "of"; "open"; "or"; "private"; "rec"; "sig"; "struct"; "then"; "to"; "true";
    "try"; "type"; "val"; "virtual"; "when"; "while"; "with" ]

(* a name that OCaml takes for a value: /new is [new_], /404 is [_404], /About-us is [about_us] *)
let value name =
  let name = String.map (function ('a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '\'') as c -> c | _ -> '_') name in
  if List.mem name keywords then name ^ "_"
  else match name.[0] with '0' .. '9' | '\'' -> "_" ^ name | _ -> String.uncapitalize_ascii name

let name = function
  | [] -> "root"
  | segments -> value (String.concat "_" (List.map (function Literal s | Param s | Rest s -> s) segments))

let is_missing = function [ Rest _ ] -> true | _ -> false

let pages app =
  let pages = List.filter_map (fun file -> Option.map (fun segments -> { file; segments }) (segments file)) (Files.mlx app) in
  let once what key =
    let seen = Hashtbl.create 16 in
    List.iter
      (fun page ->
        let k = key page.segments in
        match Hashtbl.find_opt seen k with
        | Some other -> failwith (Printf.sprintf "%s and %s have the same %s. Keep one of them." other page.file what)
        | None -> Hashtbl.add seen k page.file)
      pages
  in
  let rank = function Literal _ -> 0 | Param _ -> 1 | Rest _ -> 2 in
  List.iter
    (fun page ->
      if List.exists (function Rest _ -> true | _ -> false) (match List.rev page.segments with [] -> [] | _ :: before -> before) then
        failwith (Printf.sprintf "%s: nothing can follow a rest, it takes all there is." page.file))
    pages;
  (* what a parameter is called makes no other path *)
  once "path" (fun segments -> pattern (List.map (function Param _ -> Param "" | s -> s) segments));
  once "name in Paths" name;
  List.stable_sort (fun a b -> compare (List.map rank a.segments) (List.map rank b.segments)) pages

let is_static app =
  let main = Filename.concat app "main.mlx" in
  Sys.file_exists main && List.exists (String.starts_with ~prefix:"let static = true") (String.split_on_char '\n' (Files.read main))

(* as dune calls the module of a file: Products.Id_ *)
let module_ page = String.concat "." (List.map String.capitalize_ascii (String.split_on_char '/' (Filename.chop_suffix page.file ".mlx")))

(* the folder of the app has its name, also from inside of it *)
let app_name app = match Filename.basename app with "." -> Filename.basename (Sys.getcwd ()) | name -> name

let write ~app ~into =
  let missing, pages = List.partition (fun page -> is_missing page.segments) (pages app) in
  let not_found = String.concat "" (List.map (fun page -> Printf.sprintf " ~not_found:%s.make" (module_ page)) missing) in
  let route page = Printf.sprintf "  |> Router.page %S %s.make\n" (pattern page.segments) (module_ page) in
  let path page =
    let holes = List.filter_map (function Literal _ -> None | Param p -> Some (p, value p) | Rest r -> Some ("*", value r)) page.segments in
    Printf.sprintf "let %s %s = Router.at Main.base %S [%s]\n" (name page.segments)
      (if holes = [] then "()" else String.concat " " (List.map (fun (_, hole) -> "~" ^ hole) holes))
      (pattern page.segments)
      (String.concat "; " (List.map (fun (hole, value) -> Printf.sprintf "(%S, %s)" hole value) holes))
  in
  let made = "(* Made of the files of this app. *)\nmodule Router = Fur.Router\n" in
  Files.write (Filename.concat into "routes.ml")
    (Printf.sprintf
       "%slet base = Main.base\n\
        let template = Main.template\n\
        let router =\n\
       \  Router.make ~base%s ()\n\
        %slet mount : Fur.Mount.t = { base; root = Layout.make; router; document = template; app = %S; static = %b }\n"
       made not_found
       (String.concat "" (List.map route pages))
       (app_name app) (is_static app));
  Files.write (Filename.concat into "paths.ml") (made ^ String.concat "" (List.map path pages))
