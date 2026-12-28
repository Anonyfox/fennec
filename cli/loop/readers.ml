type about = { face : string; takes : string list; shows : string list }

let everything = [ "*" ]
let unknown face = { face; takes = everything; shows = everything }
let words line = List.filter (( <> ) "") (String.split_on_char ' ' line)

let of_text text =
  let rec go = function
    | first :: shows :: rest -> (match words first with face :: takes -> { face; takes; shows = words shows } | [] -> unknown "?") :: go rest
    | [ _ ] | [] -> []
  in
  go (String.split_on_char '\n' text)

let who modules ~about ~users ~means_another ?others id =
  let name = String.capitalize_ascii (Modules.about modules id).name in
  let takes_it other = let { takes; _ } = about other in takes == everything || List.exists (fun its -> its = "*" || its = name) takes in
  (* Whoever is in a folder has the names of all that is there before him, and nearly nobody means the one that has come or gone. Who is outside and says the folder can do anything with it. *)
  let is_told names = match others with None -> true | Some others -> List.exists (fun name -> List.mem name others) names in
  let means_it other =
    others = None || (not (List.mem name (Modules.about modules other).within)) || is_told (Modules.names_of modules other) || List.exists (fun way -> List.mem way (Modules.names_of modules other)) (Modules.path (Modules.about modules id).within)
  in
  let again = Hashtbl.create 16 in
  let add other = if other <> id then Hashtbl.replace again other () in
  if means_another then begin
    (* by whom they are spoken of, as far as it matters here *)
    let spoken_of = Hashtbl.create 64 in
    let all = ref [] in
    let one other =
      if not (Modules.about modules other).is_folder then begin
        let { shows; _ } = about other in
        if List.mem "*" shows then all := other :: !all else List.iter (fun path -> List.iter (fun its -> if its <> id || is_told (String.split_on_char '.' path) then Hashtbl.add spoken_of its other) (Modules.of_path modules path)) shows
      end
    in
    List.iter one users;
    let seen = Hashtbl.create 16 in
    let rec reach it =
      if not (Hashtbl.mem seen it) then begin
        Hashtbl.replace seen it ();
        List.iter (fun other -> if it <> id || means_it other then add other) (Modules.needed_by modules it);
        List.iter reach (Hashtbl.find_all spoken_of it)
      end
    in
    reach id;
    List.iter reach !all
  end;
  List.iter (fun other -> if takes_it other then add other) users;
  Hashtbl.fold (fun other () all -> other :: all) again [] |> List.sort compare

let%test "of those in a folder only who names what has come, and whoever outside names the folder" =
  let modules = Modules.create () in
  let put ?(within = [ "Pages" ]) ?(is_folder = false) name names =
    let id = Modules.put modules { objects = "o"; name; within; is_folder; source = name ^ ".ml"; interface = None } in
    Modules.names modules id names;
    id
  in
  let folder = put "pages" [] ~is_folder:true in
  let means_it = put "pages__New" [ "Card" ] and other = put "pages__Old" [ "List" ] and outside = put "server" [ "Pages" ] ~within:[] in
  let about _ = { face = ""; takes = []; shows = [] } in
  let who others = who modules ~about ~users:[ means_it; other; outside ] ~means_another:true ?others folder in
  who (Some [ "Card" ]) = List.sort compare [ means_it; outside ] && who None = List.sort compare [ means_it; other; outside ]
