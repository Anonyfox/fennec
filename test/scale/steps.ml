type model = { areas : int; apps : int; first : (string, string) Hashtbl.t; current : (string, string) Hashtbl.t; random : Random.State.t; mutable number : int; mutable had : (string * string) list (* texts of before *) }

let start ~areas ~apps ~seed =
  let first = Hashtbl.of_seq (List.to_seq (Grown.files ~areas ~apps)) in
  let random = Random.State.make [| seed |] in
  { areas; apps; first; current = Hashtbl.copy first; random; number = Random.State.int random 1000 * 1000; had = [] }

let changed { first; current; _ } =
  let of_first = Hashtbl.fold (fun file text all -> if Hashtbl.find_opt current file <> Some text then file :: all else all) first [] in
  List.sort compare (Hashtbl.fold (fun file _ all -> if Hashtbl.mem first file then all else file :: all) current of_first)

let save model =
  let any list = List.nth list (Random.State.int model.random (List.length list)) in
  model.number <- model.number + 1;
  let save_of = any (Saves.all ~apps:model.apps ~area:(Random.State.int model.random model.areas)) in
  (save_of.name, save_of.file, Some (save_of.change model.number (Option.value (Hashtbl.find_opt model.first save_of.file) ~default:"")))

(* What changes between modules: a workflow begins to use another one or a collection, speaks of its types, or takes it over, and has it no longer with the next such save. And what is nobody
   else's affair: something inside, and what is said about it. *)
let between model =
  let below n = Random.State.int model.random n in
  let any list = List.nth list (below (List.length list)) in
  let i = below model.areas in
  let file = Printf.sprintf "workflows/%s/flow%d_%d.ml" (Grown.folder i) i (below 4) in
  model.number <- model.number + 1;
  let n = model.number in
  (* those of the areas before need none of this one's *)
  let other = if i = 0 then Printf.sprintf "Item%d" (below model.areas) else any [ Printf.sprintf "Item%d" (below model.areas); Printf.sprintf "Flow%d_%d" (below i) (below 4) ] in
  let of_type = if String.starts_with ~prefix:"Item" other then ".t" else ".outcome_1" in
  let what, more =
    any
      [ ("uses", Printf.sprintf "let used () = ignore %s.%s; %d\n" other (if of_type = ".t" then "label" else "worth") n);
        ("speaks of", Printf.sprintf "let same (it : %s%s) = it\nlet number = %d\n" other of_type n);
        ("includes", Printf.sprintf "module Taken = struct include %s let number = %d end\n" other n);
        ("inside", Printf.sprintf "let inside x = let twice y = y * %d in %s twice x\n" n (if below 2 = 0 then "let more z = z + 1 in more @@" else ""));
        ("says", Printf.sprintf "(** %d *)\nlet said = 1\n" n) ]
  in
  (what, file, Some (Option.value (Hashtbl.find_opt model.first file) ~default:"" ^ more))

(* The same for what a browser loads, where the order of its modules can become another one: a card shows what one of an area before says, or a collection asks another one. *)
let between_loaded model =
  let below n = Random.State.int model.random n in
  let i = 1 + below (model.areas - 1) in
  let file, other =
    if below 2 = 0 then (Printf.sprintf "collections/%s/item%d.ml" (Grown.folder i) i, Printf.sprintf "Item%d.label" (below i))
    else (Printf.sprintf "web/components/%s/card%d_%d.mlx" (Grown.folder i) i (below 3), Printf.sprintf "Card%d_%d.size" (below i) (below 3))
  in
  model.number <- model.number + 1;
  ("uses in a browser", file, Some (Option.value (Hashtbl.find_opt model.first file) ~default:"" ^ Printf.sprintf "let used () = ignore %s; %d\n" other model.number))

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
  (* the island shows another component, one that reads on the server, or its own again *)
  | n, _ when n < 45 ->
    let file = "web/components/islands/dial.mlx" in
    let shows = if below 8 = 0 then "<Worth />" else any [ "<Scale />"; "<Scale /><Needle />"; "<Needle />" ] in
    [ ("the island shows " ^ shows, file, Option.map (Fennec_dev.Scaffold.subst ~find:"<Needle />" ~repl:shows) (Hashtbl.find_opt first file)) ]
  (* a text that the server reads: nothing is compiled from it *)
  | n, _ when n < 47 -> model.number <- model.number + 1; [ ("a text", "private/texts/terms.md", Some (Printf.sprintf "# Terms %d\n" model.number)) ]
  | n, _ when n < 52 -> List.init (2 + below 3) (fun _ -> save model)
  | n, _ when n < 55 -> let i = below areas in [ ("delete", Printf.sprintf "web/components/%s/%s" (Grown.folder i) (card i), None) ]
  | n, _ when n < 62 -> (
    let i = below areas in
    let name = card i in
    let old = Printf.sprintf "web/components/%s/%s" (Grown.folder i) name in
    match Hashtbl.find_opt current old with Some text -> [ ("moved", old, None); ("to here", "web/components/moved/" ^ name, Some text) ] | None -> [ save model ])
  | n, _ when n < 69 -> [ between model ]
  | n, _ when n < 75 && areas > 1 -> [ between_loaded model ]
  | n, _ when n < 82 && model.had <> [] -> let file, text = any model.had in [ ("as it was once", file, Some text) ]
  | _ -> [ save model ]

let keep model file text =
  Option.iter (fun text -> model.had <- (file, text) :: List.filteri (fun i _ -> i < 30) model.had) (Hashtbl.find_opt model.current file);
  match text with Some text -> Hashtbl.replace model.current file text | None -> Hashtbl.remove model.current file

let is_beyond_dune model ~dune file = file = "server.ml" && dune <> [] && (not (List.mem file dune)) && Hashtbl.find_opt model.current file <> Hashtbl.find_opt model.first file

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
