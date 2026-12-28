type what = Prepare | Compile
type job = { id : Modules.id; what : what; turn : int }

type state = {
  mutable to_prepare : bool;
  mutable is_new : bool; (* it says something else than when it was compiled: what it will mean to others is anybody's guess *)
  mutable to_compile : bool; (* since it was compiled, it or something that it needs has become another *)
  mutable is_tried : bool; (* as it is now, and came out wrong *)
  mutable error : string option;
  mutable is_held : bool; (* something that it needs, or that this needs, is wrong *)
  mutable running : (int * what) option;
  mutable is_unplanned : bool;
}

(* The one that has the longest way behind it first: what waits for it takes that long however many there are to do the rest. *)
module Jobs = Set.Make (struct
  type t = float * job
  let compare (way, a) (other, b) = match Float.compare other way with 0 -> Int.compare a.turn b.turn | order -> order
end)

type t = {
  modules : Modules.t;
  states : (Modules.id, state) Hashtbl.t; (* only of those that something was ever done with *)
  waits_for : (Modules.id, int) Hashtbl.t; (* those that are not decided yet, with the number of such ones that they need *)
  mutable ready : Jobs.t;
  mutable unplanned : Modules.id list; (* what they need is another thing since the others were counted *)
  ways : (Modules.id, float) Hashtbl.t; (* how long it takes from the start of one until the last of those that wait for it is done *)
  takes : Modules.id -> float;
  share : int;
  mutable turn : int;
}

let create ?(takes = Fun.const 1.) ?(share = 8) modules = { takes; share; ways = Hashtbl.create 64; modules; states = Hashtbl.create 64; waits_for = Hashtbl.create 64; ready = Jobs.empty; unplanned = []; turn = 0 }

let state t id =
  match Hashtbl.find_opt t.states id with
  | Some state -> state
  | None -> let state = { to_prepare = false; is_new = false; to_compile = false; is_tried = false; error = None; is_held = false; running = None; is_unplanned = false } in Hashtbl.replace t.states id state; state

let undecided t id = Hashtbl.mem t.waits_for id

let rec way t id =
  match Hashtbl.find_opt t.ways id with
  | Some way -> way
  | None ->
    (* some may need each other, which is wrong and has to end all the same *)
    Hashtbl.replace t.ways id 0.;
    let longest = List.fold_left (fun longest other -> if undecided t other then Float.max longest (way t other) else longest) 0. (Modules.needed_by t.modules id) in
    let way = t.takes id +. longest in
    Hashtbl.replace t.ways id way;
    way

let queue t id what =
  let state = state t id in
  if state.running = None then begin
    t.turn <- t.turn + 1;
    state.running <- Some (t.turn, what);
    t.ready <- Jobs.add (way t id, { id; what; turn = t.turn }) t.ready
  end

let is_wanted t (job : job) = match Hashtbl.find_opt t.states job.id with Some { running = Some (turn, _); _ } -> turn = job.turn | _ -> false

(* It cannot be compiled when something that it needs is not. *)
let is_broken state = state.error <> None || state.to_compile || state.to_prepare || state.is_held

let again state =
  state.to_compile <- true;
  state.is_tried <- false;
  match state.running with Some (_, Compile) -> state.running <- None | Some (_, Prepare) | None -> ()

let has_broken_needs t id = List.exists (fun need -> match Hashtbl.find_opt t.states need with Some state -> is_broken state | None -> false) (Modules.needs t.modules id)

let rec decided t id =
  Hashtbl.remove t.waits_for id;
  let one_less other =
    match Hashtbl.find_opt t.waits_for other with
    | None -> ()
    | Some n -> Hashtbl.replace t.waits_for other (n - 1); if n = 1 then consider t other
  in
  List.iter one_less (Modules.needed_by t.modules id)

(* everything that it needs is decided *)
and consider t id =
  let state = state t id in
  if state.to_prepare || state.running <> None || state.is_unplanned then ()
  else if (state.is_held <- has_broken_needs t id; state.is_held) then begin
    (* its own error was about what it needed then *)
    if state.to_compile then (state.error <- None; state.is_tried <- false);
    decided t id
  end
  else if state.to_compile && not state.is_tried then queue t id Compile
  else decided t id

(* Those that are not decided and everybody who needs them are looked at in the order in which they need each other *)
let plan t =
  let roots = t.unplanned in
  t.unplanned <- [];
  List.iter (fun id -> Option.iter (fun state -> state.is_unplanned <- false) (Hashtbl.find_opt t.states id)) roots;
  let before = Hashtbl.fold (fun id _ all -> id :: all) t.waits_for [] in
  Hashtbl.reset t.waits_for;
  Hashtbl.reset t.ways;
  let rec reach id = if not (undecided t id) then (Hashtbl.replace t.waits_for id 0; List.iter reach (Modules.needed_by t.modules id)) in
  List.iter reach (List.filter (Modules.is_there t.modules) (roots @ before));
  let all = Hashtbl.fold (fun id _ all -> id :: all) t.waits_for [] in
  List.iter (fun id -> Hashtbl.replace t.waits_for id (List.length (List.filter (undecided t) (Modules.needs t.modules id)))) all;
  let free = List.filter (fun id -> Hashtbl.find t.waits_for id = 0) all in
  (* what runs for those that wait again began before this, and with something else *)
  let begin_again id = match state t id with { running = Some (_, Compile); _ } as state when Hashtbl.find t.waits_for id > 0 -> state.running <- None | _ -> () in
  List.iter begin_again all;
  List.iter (fun id -> if (state t id).to_prepare then queue t id Prepare) (List.sort compare all);
  List.iter (fun id -> if Hashtbl.find_opt t.waits_for id = Some 0 then consider t id) (List.sort compare free)

(* A plan looks at all that is not decided. After a save that is little; of a whole app, one plan for each of its modules would take longer than to compile them. So a plan waits until it
   is for a fair part of them, or until there is nothing else to start. *)
let plan_for t ids =
  let one id =
    let state = state t id in
    if not state.is_unplanned then (state.is_unplanned <- true; t.unplanned <- id :: t.unplanned)
  in
  List.iter one ids;
  if t.share * List.length t.unplanned >= Hashtbl.length t.waits_for then plan t

let changed t id =
  let state = state t id in
  again state;
  state.to_prepare <- true;
  state.is_new <- true;
  state.running <- None;
  plan_for t [ id ]

let gone t id =
  let who = Modules.needed_by t.modules id in
  Hashtbl.remove t.states id;
  Hashtbl.remove t.waits_for id;
  Modules.remove t.modules id;
  List.iter (fun other -> again (state t other)) who;
  plan_for t who

(* What waits can be compiled already if all that is not certain about its needs is whether they mean what they did. The one with the fewest of
   those is the least likely to be compiled twice. *)
let on_trust t =
  let can_be_trusted need = match Hashtbl.find_opt t.states need with Some state -> (not state.is_new) && (not state.is_held) && state.error = None | None -> true in
  let better id waits best =
    if waits = 0 || (match best with Some (_, fewest) -> fewest <= waits | None -> false) then best
    else
      let state = state t id in
      if state.to_compile && (not state.is_tried) && (not state.to_prepare) && state.running = None && List.for_all can_be_trusted (Modules.needs t.modules id) then Some (id, waits) else best
  in
  Option.iter (fun (id, _) -> queue t id Compile) (Hashtbl.fold better t.waits_for None)

let rec start t =
  if Jobs.is_empty t.ready && t.unplanned <> [] then plan t;
  if Jobs.is_empty t.ready then on_trust t;
  match Jobs.min_elt_opt t.ready with
  | Some ((_, job) as first) -> t.ready <- Jobs.remove first t.ready; if is_wanted t job then Some job else start t
  | None -> None

let prepared t job outcome =
  if is_wanted t job then begin
    let state = state t job.id in
    state.running <- None;
    match outcome with
    | Ok names -> state.to_prepare <- false; state.error <- None; Modules.names t.modules job.id names; plan_for t [ job.id ]
    | Error why ->
      state.error <- Some why;
      (* it waits for nobody any more *)
      if undecided t job.id then decided t job.id
  end

let compiled t job outcome =
  if is_wanted t job then begin
    let its = state t job.id in
    its.running <- None;
    let others =
      match outcome with
      | Ok others ->
        its.error <- None;
        its.is_new <- false;
        its.to_compile <- false;
        List.iter (fun id -> again (state t id)) others;
        others
      | Error why -> its.error <- Some why; its.is_tried <- true; []
    in
    (* what was compiled on trust is certain once its needs are *)
    if Hashtbl.find_opt t.waits_for job.id = Some 0 then consider t job.id;
    (* who waits for nobody would not be looked at again *)
    let waits id = match Hashtbl.find_opt t.waits_for id with Some waits -> waits > 0 | None -> false in
    match List.filter (fun id -> not (waits id)) others with [] -> () | left -> plan_for t left
  end

let once_more t (job : job) =
  if is_wanted t job then begin
    (state t job.id).running <- None;
    plan_for t [ job.id ]
  end

let settle t = Hashtbl.reset t.states; Hashtbl.reset t.waits_for; t.ready <- Jobs.empty; t.unplanned <- []

let is_done t = t.unplanned = [] && Hashtbl.fold (fun _ state none -> none && state.running = None) t.states true
let wrong t = Hashtbl.fold (fun id state all -> match state.error with Some why -> (id, why) :: all | None -> all) t.states [] |> List.sort compare
let stuck t = Hashtbl.fold (fun id _ all -> id :: all) t.waits_for [] |> List.sort compare

(* An app that is made up. A module names some of those before it. What a compiler makes of it depends on what those mean that it reads: the ones that it names, and those that their interfaces speak of.
   The digest of its interface has OCaml's numbers in it as well, and the interfaces that it goes back to stand in it with theirs. Two that go back to different ones of the same name cannot be used
   together. One that [includes] another one has the numbers of that. *)
type%fixture source = { says : int list; face : int; text : int; shows : bool; includes : bool; no_syntax : bool; no_types : bool }
type%fixture built = { from : string; about : Readers.about; imports : Imports.t }

module%fixture Made_up = struct
  type world = { modules : Modules.t; work : t; sources : (int, source) Hashtbl.t; ids : (int, Modules.id) Hashtbl.t; built : (int, built) Hashtbl.t; compiling : (int, Modules.id) Hashtbl.t; disturbed : (int, unit) Hashtbl.t }

  let name i = Printf.sprintf "M%d" i
  let number_of name = int_of_string (String.sub name 1 (String.length name - 1))
  let number about = number_of about.Modules.name
  let digest parts = Digest.string (String.concat "," parts)
  let own i built = Option.get (List.assoc (name i) built.imports)

  let compile world ~find i =
    let source = Hashtbl.find world.sources i in
    let find j = if Hashtbl.mem world.sources j then find j else None in
    let read = Hashtbl.create 8 in
    let rec reads j = if not (Hashtbl.mem read j) then Option.iter (fun it -> Hashtbl.replace read j it; List.iter (fun path -> reads (number_of (Filename.remove_extension path))) it.about.shows) (find j) in
    List.iter reads source.says;
    let read = List.sort compare (List.of_seq (Hashtbl.to_seq read)) in
    let imports = List.sort_uniq compare (List.concat_map (fun (_, it) -> it.imports) read) in
    if List.exists (fun j -> find j = None) source.says || source.no_types then Error (name i ^ " has wrong types")
    else if List.length (List.sort_uniq compare (List.map fst imports)) < List.length imports then Error "inconsistent assumptions"
    else
      let faces = List.map (fun (j, it) -> name j ^ it.about.face) read in
      let shows = if source.shows then List.map (fun j -> name j ^ ".t") source.says else [] in
      let face = digest ((string_of_int source.face :: shows) @ if source.includes then faces else []) in
      let taken = if source.includes then List.map (fun j -> own j (Option.get (find j))) source.says else [] in
      let about = { Readers.face; takes = (if source.includes then List.map name source.says else []); shows } in
      let imports = List.sort (fun a b -> compare b a) ((name i, Some (digest ((face :: faces) @ taken))) :: imports) in
      Ok { from = String.concat "," (string_of_int source.text :: faces @ taken); about; imports }

  (* everything anew, in the order of need; who needs what is wrong is not looked at *)
  let from_scratch world =
    let made = Hashtbl.create 16 and wrong = ref [] in
    List.iter
      (fun i ->
        let source = Hashtbl.find world.sources i in
        let missing j = Hashtbl.mem world.sources j && not (Hashtbl.mem made j) in
        if source.no_syntax then wrong := i :: !wrong
        else if not (List.exists missing source.says) then match compile world ~find:(Hashtbl.find_opt made) i with Ok it -> Hashtbl.replace made i it | Error _ -> wrong := i :: !wrong)
      (List.sort compare (List.of_seq (Hashtbl.to_seq_keys world.sources)));
    (made, List.sort compare !wrong)

  (* who has to be compiled again; the others are renewed *)
  let others world i it =
    let id = Hashtbl.find world.ids i in
    let before = Hashtbl.find_opt world.built i in
    Hashtbl.replace world.built i it;
    if Option.map (fun was -> was.imports) before = Some it.imports then []
    else begin
      let known = Hashtbl.create 8 in
      let rec reach id = List.iter (fun other -> if not (Hashtbl.mem known other) then (Hashtbl.replace known other (); reach other)) (Modules.needed_by world.modules id) in
      reach id;
      let of_id id = Hashtbl.find_opt world.built (number (Modules.about world.modules id)) in
      let users = List.of_seq (Hashtbl.to_seq_keys known) in
      Hashtbl.iter (fun turn id -> if Hashtbl.mem known id then Hashtbl.replace world.disturbed turn ()) world.compiling;
      let now other = Option.map (fun built -> built.imports) (Hashtbl.find_opt world.built (number_of other)) in
      let means_another = match before with Some was -> was.about.face <> it.about.face || Imports.has_lost ~before:was.imports ~now:it.imports | None -> true in
      let renew id = Option.iter (fun its -> Hashtbl.replace world.built (number (Modules.about world.modules id)) { its with imports = Imports.renewed its.imports ~now }) (of_id id) in
      (* an interface is renewed before anybody reads it, here all of them at once. Each has what it needs from those that are compiled. *)
      List.iter renew (id :: users);
      let has_error = List.filter (Hashtbl.mem known) (List.map fst (wrong world.work)) in
      has_error @ Readers.who world.modules ~about:(fun id -> match of_id id with Some its -> its.about | None -> Readers.unknown "none") ~users ~means_another id
    end

  let set world i = function
    | Some source ->
      Hashtbl.replace world.sources i source;
      let id = Modules.put world.modules { objects = "o"; name = name i; within = []; is_folder = false; source = name i ^ ".ml"; interface = None } in
      Hashtbl.replace world.ids i id;
      changed world.work id
    | None -> (
      match Hashtbl.find_opt world.ids i with
      | Some id -> Hashtbl.remove world.sources i; Hashtbl.remove world.ids i; Hashtbl.remove world.built i; gone world.work id
      | None -> ())

  (* what a job will say is settled when it starts, for that is when it reads *)
  let start world =
    Option.map
      (fun (job : job) ->
        let i = number (Modules.about world.modules job.id) in
        let source = Hashtbl.find world.sources i in
        match job.what with
        | Prepare -> let said = if source.no_syntax then Error "no syntax" else Ok (List.map name source.says) in fun () -> prepared world.work job said
        | Compile -> (
          let made = compile world ~find:(Hashtbl.find_opt world.built) i in
          Hashtbl.replace world.compiling job.turn job.id;
          fun () ->
            Hashtbl.remove world.compiling job.turn;
            if is_wanted world.work job then
              match made with
              (* that it takes over something of one that has become another one meanwhile, nobody knew *)
              | Ok it when it.about.takes <> [] && Hashtbl.mem world.disturbed job.turn -> once_more world.work job
              | Error why -> compiled world.work job (Error why)
              | Ok it -> compiled world.work job (Ok (others world i it))))
      (start world.work)

  let is_right world =
    let made, bad = from_scratch world in
    is_done world.work && stuck world.work = []
    && List.map (fun (id, _) -> number (Modules.about world.modules id)) (wrong world.work) |> List.sort compare = bad
    && Hashtbl.fold (fun i it right -> right && match Hashtbl.find_opt world.built i with Some its -> its.from = it.from && its = it | None -> false) made true
end

(* what happens: a module says something, or is gone, or one of the jobs that run comes to its end *)
type%fixture event = Says of int * source | Gone of int | Ends of int

let%fixture events () =
  let open Hunt_prop.Gen in
  let rarely = map (( = ) 0) (int_bound 7) in
  let source ?(is_right = false) i =
    let rarely = if is_right then return false else rarely in
    let* says = List.init i (fun j -> map (fun yes -> if yes then [ j ] else []) bool) |> flatten_list in
    let* face = int_bound 1 and* text = int_bound 1 and* shows = bool and* includes = rarely and* no_syntax = rarely and* no_types = rarely in
    return { says = List.concat says; face; text; shows; includes; no_syntax; no_types }
  in
  let event = oneof_weighted [ (4, let* i = int_bound 5 in map (fun source -> Says (i, source)) (source i)); (1, map (fun i -> Gone i) (int_bound 5)); (7, map (fun n -> Ends n) (int_bound 5)) ] in
  (* an app that is compiled, and what is done to it then *)
  let app = flatten_list (List.init 6 (fun i -> map (fun source -> Says (i, source)) (source ~is_right:true i))) in
  pair app (list_size (int_range 1 12) event)

let%fixture print_events (app, events) =
  let one = function
    | Says (i, s) -> Printf.sprintf "%d says %s%s%s%s" i (String.concat "," (List.map string_of_int s.says)) (Printf.sprintf " face %d text %d" s.face s.text) ((if s.shows then " shows" else "") ^ if s.includes then " includes" else "") (if s.no_syntax then " NO SYNTAX" else if s.no_types then " NO TYPES" else "")
    | Gone i -> Printf.sprintf "%d is gone" i
    | Ends n -> Printf.sprintf "ends %d" n
  in
  String.concat "; " (List.map one app @ [ "all ends" ] @ List.map one events)

let%fixture live ?share (app, events) =
  let modules = Modules.create () in
  let world = Made_up.{ modules; work = create ?share modules; sources = Hashtbl.create 8; ids = Hashtbl.create 8; built = Hashtbl.create 8; compiling = Hashtbl.create 8; disturbed = Hashtbl.create 8 } in
  let running = ref [] in
  let start_all () = let rec go () = match Made_up.start world with Some finish -> running := !running @ [ finish ]; go () | None -> () in go () in
  let finish n =
    match !running with
    | [] -> ()
    | jobs -> let n = n mod List.length jobs in let finish = List.nth jobs n in running := List.filteri (fun i _ -> i <> n) jobs; finish ()
  in
  let happen event = (match event with Says (i, source) -> Made_up.set world i (Some source) | Gone i -> Made_up.set world i None | Ends n -> finish n); start_all () in
  let rec to_the_end n = if n > 10_000 then () else if !running <> [] then (finish n; start_all (); to_the_end (n + 1)) in
  List.iter happen app;
  to_the_end 0;
  List.iter happen events;
  to_the_end 0;
  world

let%prop "in whatever order things change and end, all is as if it were compiled anew [budget 800ms: 2,000 stories]" =
  Hunt_prop.forall ~count:2000 ~print:print_events (events ()) (fun events -> Made_up.is_right (live events))

let%prop "and so it is when nothing is planned before there is nothing else to do [budget 800ms: 2,000 stories]" =
  Hunt_prop.forall ~count:2000 ~print:print_events (events ()) (fun events -> Made_up.is_right (live ~share:0 events))

let%fixture run work ends =
  let rec go done_ = match start work with Some job -> go (ends job :: done_) | None -> List.rev done_ in
  go []

let%test "a text is compiled and nobody else; what means something else goes on to who reads it" =
  let modules = Modules.create () in
  let put name says = let id = Modules.put modules { objects = "o"; name; within = []; is_folder = false; source = name ^ ".ml"; interface = None } in Modules.names modules id says; id in
  let item = put "item" [] in
  let card = put "card" [ "Item" ] in
  let page = put "page" [ "Card" ] in
  let work = create modules in
  let ends others (job : job) =
    (match job.what with Prepare -> prepared work job (Ok (if job.id = card then [ "Item" ] else [])) | Compile -> compiled work job (Ok (others job.id)));
    (job.id, job.what)
  in
  changed work item;
  let text = run work (ends (Fun.const [])) in
  changed work item;
  let face = run work (ends (fun id -> if id = item then [ card ] else [])) in
  text = [ (item, Prepare); (item, Compile) ] && face = [ (item, Prepare); (item, Compile); (card, Compile) ] && is_done work && not (List.mem_assoc page face)

let%test "what many have to wait for comes first" =
  let modules = Modules.create () in
  let put name says = let id = Modules.put modules { objects = "o"; name; within = []; is_folder = false; source = name ^ ".ml"; interface = None } in Modules.names modules id says; id in
  let item = put "item" [] in
  let notes = List.map (fun name -> put name [ "Item" ]) [ "a"; "b"; "c" ] in
  let page = put "page" [ "Item" ] in
  let routes = put "routes" [ "Page" ] in
  let work = create ~takes:(fun id -> if id = routes then 90. else 20.) modules in
  let ends (job : job) =
    (match job.what with Prepare -> prepared work job (Ok []) | Compile -> compiled work job (Ok (Modules.needed_by modules job.id)));
    if job.what = Compile then Some job.id else None
  in
  changed work item;
  List.filter_map Fun.id (run work ends) = [ item; page; routes ] @ notes
