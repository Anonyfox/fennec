type model = { areas : int; apps : int; first : (string, string) Hashtbl.t; current : (string, string) Hashtbl.t; random : Random.State.t; mutable number : int }

let start ~areas ~apps ~seed =
  let first = Hashtbl.of_seq (List.to_seq (Grown.files ~areas ~apps)) in
  let random = Random.State.make [| seed |] in
  { areas; apps; first; current = Hashtbl.copy first; random; number = Random.State.int random 1000 * 1000 }

let changed { first; current; _ } =
  let of_first = Hashtbl.fold (fun file text all -> if Hashtbl.find_opt current file <> Some text then file :: all else all) first [] in
  List.sort compare (Hashtbl.fold (fun file _ all -> if Hashtbl.mem first file then all else file :: all) current of_first)

let save model =
  let any list = List.nth list (Random.State.int model.random (List.length list)) in
  model.number <- model.number + 1;
  let save_of = any (Saves.all ~apps:model.apps ~area:(Random.State.int model.random model.areas)) in
  (save_of.name, save_of.file, Some (save_of.change model.number (Option.value (Hashtbl.find_opt model.first save_of.file) ~default:"")))

let next model =
  let { areas; first; current; random; _ } = model in
  let below n = Random.State.int random n in
  let any list = List.nth list (below (List.length list)) in
  let undo file = ("undo", file, Hashtbl.find_opt first file) in
  let card i = Printf.sprintf "card%d_%d.mlx" i (below 3) in
  match (below 100, changed model) with
  | n, (_ :: _ as files) when n < 30 -> [ undo (any files) ]
  | n, (_ :: _ as files) when n < 36 -> List.map undo files
  (* no page has a script any more, or some have one again *)
  | n, _ when n < 41 ->
    let layouts = List.init (if below 2 = 0 then model.apps else 1) (Printf.sprintf "web/apps/app%d/layout.mlx") in
    let without = "\nlet static = true\n" in
    let turned file =
      let text = Option.value (Hashtbl.find_opt current file) ~default:"" in
      if String.ends_with ~suffix:without text then ("with a script again", file, Hashtbl.find_opt first file) else ("without a script", file, Some (text ^ without))
    in
    List.map turned layouts
  | n, _ when n < 49 -> List.init (2 + below 3) (fun _ -> save model)
  | n, _ when n < 52 -> let i = below areas in [ ("delete", Printf.sprintf "web/components/%s/%s" (Grown.folder i) (card i), None) ]
  | n, _ when n < 60 -> (
    let i = below areas in
    let name = card i in
    let old = Printf.sprintf "web/components/%s/%s" (Grown.folder i) name in
    match Hashtbl.find_opt current old with Some text -> [ ("moved", old, None); ("to here", "web/components/moved/" ^ name, Some text) ] | None -> [ save model ])
  | _ -> [ save model ]

let keep model file text = match text with Some text -> Hashtbl.replace model.current file text | None -> Hashtbl.remove model.current file

(* File "web/components/a.mlx", line 3, characters 1-2: an error is told with it, and so is a warning *)
let wrong_files printed =
  let lines = String.split_on_char '\n' printed in
  let named line = match String.split_on_char '"' line with "File " :: file :: _ -> Some file | _ -> None in
  let rec go at = function
    | line :: rest when named line <> None -> go (named line) rest
    | line :: rest when String.starts_with ~prefix:"Error" line -> Option.to_list at @ go None rest
    | _ :: rest -> go at rest
    | [] -> []
  in
  List.sort_uniq compare (go None lines)


let%test "the same number makes the same steps, and only what differs is changed" =
  let all () = let model = start ~areas:4 ~apps:2 ~seed:7 in let steps = List.init 20 (fun _ -> let step = next model in List.iter (fun (_, file, text) -> keep model file text) step; step) in (steps, changed model) in
  all () = all () && changed (start ~areas:4 ~apps:2 ~seed:7) = []

let%test "the files that dune finds something wrong in" =
  wrong_files "File \"a.ml\", line 1:\nWarning 1: x\nFile \"b.ml\", line 3, characters 1-2:\n3 | x\nError: y\nFile \"b.ml\", line 3:\nError: y" = [ "b.ml" ]
