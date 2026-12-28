type id = int
type about = { objects : string; name : string; within : string list; is_folder : bool; source : string; interface : string option }

(* A name can mean another module when one comes or goes, so what is kept is the names: who says one is known by it, and what it means is looked up
   when somebody asks. What all of them say is few names each, so that costs nothing. *)
type t = {
  modules : (id, about) Hashtbl.t;
  by_name : (string * string, id) Hashtbl.t; (* objects, name as in Card *)
  by_unit : (string, id) Hashtbl.t; (* the same, wherever it is *)
  by_file : (string, id) Hashtbl.t;
  open_to_all : (string, id) Hashtbl.t; (* by the name that anybody can say *)
  in_folder : (string * string, id) Hashtbl.t; (* objects, folder as in Pages__Shop: all that is below it *)
  of_folder : (string, id) Hashtbl.t; (* the same, for who is outside and names only the folder *)
  said : (id, string list) Hashtbl.t;
  saying : (string, id) Hashtbl.t;
  mutable next : id;
  mutable version : int;
  (* what was looked up already *)
  known_needs : (id, id list) Hashtbl.t;
  known_needed_by : (id, id list) Hashtbl.t;
  known_all_needs : (id, id list) Hashtbl.t; (* of this [version] *)
  known_all_users : (id, id list) Hashtbl.t;
  digests : (id, string) Hashtbl.t; (* of what they say *)
  known_places : (id, string) Hashtbl.t;
}

let create () =
  let table () = Hashtbl.create 256 in
  { modules = table (); by_name = table (); by_unit = table (); by_file = table (); open_to_all = table (); in_folder = table (); of_folder = table (); said = table (); saying = table (); next = 0; version = 0; known_needs = table (); known_needed_by = table (); known_all_needs = table (); known_all_users = table (); digests = table (); known_places = table () }

let capital = String.capitalize_ascii
let about t id = Hashtbl.find t.modules id
let is_there t id = Hashtbl.mem t.modules id
let find t ~objects ~name = Hashtbl.find_opt t.by_name (objects, capital name)
let of_file t file = Hashtbl.find_opt t.by_file file
let below t ~objects folder = Hashtbl.find_all t.in_folder (objects, folder)
let all t = Hashtbl.fold (fun id _ all -> id :: all) t.modules [] |> List.sort Int.compare

let rec without id table key =
  (* the other modules of this key stay *)
  match Hashtbl.find_opt table key with
  | None -> ()
  | Some first when first = id -> Hashtbl.remove table key
  | Some other -> Hashtbl.remove table key; without id table key; Hashtbl.add table key other

let version t = t.version

let is_another t =
  t.version <- t.version + 1;
  Hashtbl.reset t.known_all_needs;
  Hashtbl.reset t.known_all_users

let names_ t id said =
  List.iter (without id t.saying) (Option.value (Hashtbl.find_opt t.said id) ~default:[]);
  let said = List.sort_uniq compare said in
  Hashtbl.replace t.said id said;
  Hashtbl.remove t.digests id;
  List.iter (fun name -> Hashtbl.add t.saying name id) said

let forget_place t id =
  let was = about t id in
  Hashtbl.remove t.by_name (was.objects, capital was.name);
  without id t.by_unit (capital was.name);
  List.iter (fun file -> if Hashtbl.find_opt t.by_file file = Some id then Hashtbl.remove t.by_file file) (was.source :: Option.to_list was.interface);
  if was.within = [] then without id t.open_to_all (capital was.name);
  List.iter (fun folder -> without id t.in_folder (was.objects, folder); without id t.of_folder folder) was.within

let place t id about =
  Hashtbl.replace t.modules id about;
  Hashtbl.remove t.known_places id;
  Hashtbl.replace t.by_name (about.objects, capital about.name) id;
  Hashtbl.add t.by_unit (capital about.name) id;
  List.iter (fun file -> Hashtbl.replace t.by_file file id) (about.source :: Option.to_list about.interface);
  if about.within = [] then Hashtbl.add t.open_to_all (capital about.name) id;
  List.iter (fun folder -> Hashtbl.add t.in_folder (about.objects, folder) id; Hashtbl.add t.of_folder folder id) about.within

(* What it is called in the folder where it is: [Index] for [Pages__Shop__Index]. *)
let short folders name =
  match folders with [] -> capital name | folder :: _ -> let n = String.length folder + 2 in String.sub name n (String.length name - n)

(* The names that can lead to it, its own and those of the folders around it. *)
let ways it =
  let rec go = function folder :: above -> short above folder :: go above | [] -> [] in
  let around = List.rev it.within in
  if it.is_folder then go around else short around it.name :: go around

(* A module that comes or goes changes what its names mean, for those who say them, and a folder's own is needed by all that is in it. Everybody else
   needs what they needed: in a large app that is nearly all. *)
let look_again t it =
  is_another t;
  Hashtbl.reset t.known_needed_by;
  let forget = Hashtbl.remove t.known_needs in
  List.iter (fun name -> List.iter forget (Hashtbl.find_all t.saying name)) (ways it @ it.within);
  List.iter forget (Hashtbl.find_all t.in_folder (it.objects, capital it.name))

let put t it =
  match find t ~objects:it.objects ~name:it.name with
  | Some id when about t id = it -> id
  | known ->
    let id = match known with Some id -> look_again t (about t id); forget_place t id; id | None -> t.next <- t.next + 1; t.next - 1 in
    place t id it;
    look_again t it;
    Hashtbl.remove t.known_needs id;
    id

let remove t id =
  look_again t (about t id);
  names_ t id [];
  forget_place t id;
  List.iter (fun known -> Hashtbl.remove known id) [ t.known_needs; t.known_needed_by ];
  Hashtbl.remove t.known_places id;
  Hashtbl.remove t.said id;
  Hashtbl.remove t.digests id;
  Hashtbl.remove t.modules id

(* What a name means for a module: the nearest folder that has it. A folder itself stands for all that is in it, and so does a library that
   keeps its modules to itself. *)
let meant t from name =
  let rec look = function
    | folder :: around -> (
      let inside = folder ^ "__" ^ name in
      match (Hashtbl.find_all t.in_folder (from.objects, inside), Hashtbl.find_opt t.by_name (from.objects, inside)) with
      | (_ :: _ as several), _ -> several
      | [], Some one -> [ one ]
      | [], None -> look around)
    | [] -> (
      match Hashtbl.find_opt t.open_to_all name with
      | Some one -> [ one ]
      | None -> Hashtbl.find_all t.of_folder name)
  in
  look (List.rev from.within)

(* [Pages.Shop.Index.t] in what is compiled: each folder says with an alias who is in it, and is read on the way *)
let of_path t path =
  let rec go name inside =
    let one id =
      if not (about t id).is_folder then [ id ]
      else id :: (match inside with next :: inside -> go (name ^ "__" ^ next) inside | [] -> List.filter (( <> ) id) (Hashtbl.find_all t.of_folder name))
    in
    List.concat_map one (Hashtbl.find_all t.by_unit name)
  in
  match String.split_on_char '.' path with name :: inside -> go name inside | [] -> []

let names_of t id = Option.value (Hashtbl.find_opt t.said id) ~default:[]

let once known look t id = match Hashtbl.find_opt (known t) id with Some found -> found | None -> let found = look t id in Hashtbl.replace (known t) id found; found

let meaning t id names =
  let it = about t id in
  let around = if it.is_folder then [] else List.filter_map (fun folder -> find t ~objects:it.objects ~name:folder) it.within in
  List.filter (( <> ) id) (around @ List.concat_map (meant t it) names) |> List.sort_uniq compare

let needs = once (fun t -> t.known_needs) @@ fun t id -> meaning t id (names_of t id)

let path within = List.rev (snd (List.fold_left (fun (around, path) folder -> ([ folder ], short around folder :: path)) ([], []) within))

(* As one text, in which a folder ends with what is smaller than any letter: [area20] is before [area200], and [Area20__Index] would be behind [Area200__Index]. *)
let full_name =
  once (fun t -> t.known_places) @@ fun t id ->
  let it = about t id in
  String.concat "\000" (path it.within @ if it.is_folder then [] else [ (match List.rev it.within with [] -> capital it.name | around -> short around it.name) ])

let needed_by =
  once (fun t -> t.known_needed_by) @@ fun t id ->
  let it = about t id in
  let say name = List.filter (fun other -> List.mem id (meant t (about t other) name)) (Hashtbl.find_all t.saying name) in
  let inside = if it.is_folder then List.filter (fun other -> not (about t other).is_folder) (Hashtbl.find_all t.in_folder (it.objects, capital it.name)) else [] in
  List.filter (( <> ) id) (inside @ List.concat_map say (ways it)) |> List.sort_uniq compare

let closure next id =
  let seen = Hashtbl.create 64 in
  let rec go id = List.iter (fun other -> if not (Hashtbl.mem seen other) then (Hashtbl.replace seen other (); go other)) (next id) in
  go id;
  Hashtbl.remove seen id;
  Hashtbl.fold (fun id () all -> id :: all) seen [] |> List.sort compare

let all_needs = once (fun t -> t.known_all_needs) (fun t -> closure (needs t))
let all_users = once (fun t -> t.known_all_users) (fun t -> closure (needed_by t))
let names_digest = once (fun t -> t.digests) (fun t id -> Digest.string (String.concat " " (names_of t id)))

let names t id said =
  if Hashtbl.find_opt t.said id <> Some (List.sort_uniq compare said) then begin
    let before = needs t id in
    is_another t;
    names_ t id said;
    Hashtbl.remove t.known_needs id;
    List.iter (Hashtbl.remove t.known_needed_by) (before @ needs t id)
  end

let%fixture app () =
  let t = create () in
  let shared name = put t { objects = "o"; name; within = []; is_folder = false; source = "web/components/" ^ name ^ ".mlx"; interface = None } in
  let page name file =
    let deeper all folder = match all with inner :: _ when folder <> "" -> (inner ^ "__" ^ capital folder) :: all | _ -> all in
    let folders = match Filename.dirname file with "." -> "" | folders -> folders in
    let within = List.rev (List.fold_left deeper [ "Pages" ] (String.split_on_char '/' folders)) in
    put t { objects = "p"; name = "pages__" ^ name; within; is_folder = false; source = "web/apps/" ^ file; interface = None } in
  (t, shared, page)

let%test "a page means what is next to it, and else what all can name" =
  let t, shared, page = app () in
  let card = shared "card" and order = shared "order" in
  let index = page "Shop__Index" "shop/index.mlx" and own = page "Shop__Order" "shop/order.mlx" and other = page "Desk__Index" "desk/index.mlx" in
  List.iter (fun id -> names t id [ "Card"; "Order"; "Fur" ]) [ index; other ];
  needs t index = [ card; own ] && needs t other = List.sort compare [ card; order ] && needed_by t own = [ index ] && needed_by t order = [ other ] && needed_by t card = [ index; other ]

let%test "a module that comes takes the name, and one that goes gives it back" =
  let t, shared, page = app () in
  let order = shared "order" and index = page "Shop__Index" "shop/index.mlx" in
  names t index [ "Order" ];
  let before = needs t index in
  let own = page "Shop__Order" "shop/order.mlx" in
  let while_there = needs t index in
  remove t own;
  before = [ order ] && while_there = [ own ] && needs t index = [ order ] && of_file t "shop/order.mlx" = None && needed_by t order = [ index ]

let%test "a folder of pages stands for all in it, and so does a library for who is outside" =
  let t, _, page = app () in
  let one = page "Shop__Products__Index" "shop/products/index.mlx" and two = page "Shop__Products__New" "shop/products/new.mlx" and routes = page "Routes" "routes.ml" in
  let server = put t { objects = "s"; name = "dune__exe__Server"; within = [ "Dune__exe" ]; is_folder = false; source = "server.ml"; interface = None } in
  names t routes [ "Shop" ];
  names t server [ "Pages" ];
  needs t routes = [ one; two ] && needs t server = [ one; two; routes ] && needed_by t one = [ routes; server ] && needed_by t routes = [ server ]

let%test "what stands in an interface" =
  let t, shared, page = app () in
  let card = shared "card" and index = page "Shop__Index" "shop/index.mlx" and other = page "Shop__New" "shop/new.mlx" in
  let folder name within = put t { objects = "p"; name; within; is_folder = true; source = name; interface = None } in
  let pages = folder "pages" [ "Pages" ] and shop = folder "pages__Shop" [ "Pages"; "Pages__Shop" ] in
  of_path t "Card.t" = [ card ] && of_path t "Card.Set.t" = [ card ] && of_path t "Pages.Shop.Index.t" = [ pages; shop; index ] && of_path t "Pages__Shop__Index.t" = [ index ] && of_path t "Burrow.t" = []
  && List.sort compare (of_path t "Pages.Shop") = List.sort compare [ pages; shop; index; other ]

let%test "what is moved keeps who needs it" =
  let t, shared, _ = app () in
  let card = shared "card" and list = shared "list" in
  names t list [ "Card" ];
  let moved = put t { objects = "o"; name = "card"; within = []; is_folder = false; source = "web/components/parts/card.mlx"; interface = Some "web/components/parts/card.mli" } in
  moved = card && needed_by t card = [ list ] && of_file t "web/components/card.mlx" = None && of_file t "web/components/parts/card.mli" = Some card

let%test "who is in a folder needs the module of it, which a new page changes" =
  let t, _, page = app () in
  let index = page "Shop__Index" "shop/index.mlx" and deep = page "Shop__P__Pack___Index" "shop/p/pack_/index.mlx" and desk = page "Desk__Index" "desk/index.mlx" in
  let shop = put t { objects = "p"; name = "pages__Shop"; within = [ "Pages"; "Pages__Shop" ]; is_folder = true; source = "web/apps/pages__Shop.ml-gen"; interface = None } in
  let routes = page "Routes" "routes.ml" in
  names t routes [ "Shop" ];
  names t index [ "P" ];
  needed_by t shop = List.sort compare [ index; deep; routes ] && needs t desk = [] && needs t index = List.sort compare [ deep; shop ] && needed_by t deep = [ index; routes ]

let%prop "what is remembered is what looking it up again finds [budget 2s: looks everything up twice after each change]" [@count 30] = fun (seeds : int list) ->
  let t = create () in
  let folders = [| []; [ "Pages" ]; [ "Pages"; "Pages__Shop" ]; [ "Pages"; "Pages__Shop"; "Pages__Shop__Parts" ]; [ "Pages"; "Pages__Desk" ] |] and names_there = [| "Card"; "Index"; "Shop"; "Parts"; "Pages" |] in
  let pick all n = all.(abs n mod Array.length all) in
  let about n =
    let within = pick folders n in
    let around = match List.rev within with [] -> "" | folder :: _ -> folder ^ "__" in
    if within <> [] && n mod 7 = 0 then { objects = "p"; name = List.nth within (List.length within - 1); within; is_folder = true; source = "f"; interface = None }
    else { objects = (if within = [] then "o" else "p"); name = around ^ pick names_there (n / 5); within; is_folder = false; source = string_of_int (n mod 90); interface = None }
  in
  let look () = List.map (fun id -> (needs t id, needed_by t id, (all_needs t id, all_users t id))) (all t) in
  List.for_all
    (fun n ->
      let n = abs n in
      (match all t with
       | _ :: _ as there when n mod 4 = 0 -> remove t (List.nth there (n / 4 mod List.length there))
       | _ -> let id = put t (about (n / 4)) in names t id [ pick names_there (n / 11); pick names_there (n / 13); "List" ]);
      let remembered = look () in
      List.iter Hashtbl.reset [ t.known_needs; t.known_needed_by; t.known_all_needs; t.known_all_users ];
      let again = look () in
      remembered = again)
    seeds
