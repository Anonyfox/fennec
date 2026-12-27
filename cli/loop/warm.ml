type t = { places : Side.places; scripts : string list; server : Side.t; browser : Side.t; served : Served.t; pool : Side.pool; root : string; home : string; mutable since : float option; mutable is_behind : bool; program : Program.t; mutable order : int * (Modules.id option * string) list; mutable missed : string list }
type tests = { files : string list; only : string list; libraries : (string * string) list }
type answer = { wrong : Side.wrong list; warned : Side.wrong list; server : string list; browser : string list; ms : float }

let cores = max 2 (Domain.recommended_domain_count ())

let create (places : Side.places) ~ask =
  let pool = Pool.create ~most:cores in
  (* dune is asked once for all *)
  let answers = Hashtbl.create 2 in
  let ask targets = match Hashtbl.find_opt answers targets with Some said -> said | None -> let said = ask (Program.targets ~home:places.home @ Served.questions places @ targets) in Hashtbl.replace answers targets said; said in
  let scripts = Served.scripts_there places in
  let side context ~is_there = Side.create places ~context ~is_there ~ask ~pool in
  let server = side "default" ~is_there:true in
  let said = Hashtbl.fold (fun _ said all -> said :: all) answers [] in
  let program = Program.derive (List.concat_map (Recipe.rules ~root:places.rules) said) ~dune:places.dune ~home:places.home in
  let browser = side "browser" ~is_there:(scripts <> []) in
  let served = Served.create places ~ask:(fun _ -> String.concat "\n" said) ~browser in
  { places; scripts; server; browser; served; pool; root = places.root; home = places.home; since = None; program; order = (-1, []); is_behind = false; missed = [] }

let step_both (t : t) = Side.step t.server; Side.step t.browser

(* A script that has come or gone is a rule of dune's that has: a page that loads for itself, the first island, a layout that says [static]. *)
let has_other_scripts t =
  let scripts model = List.sort compare (List.map fst (Fennec_layout.Glue.entries model)) in
  match Fennec_layout.Model.read (Filename.concat t.root t.home) with model -> scripts model <> t.scripts | exception Failure _ -> false

let save (t : t) files =
  let read file = (file, match In_channel.with_open_bin (Filename.concat t.root file) In_channel.input_all with text -> Some text | exception Sys_error _ -> None) in
  let served, others = List.partition (Served.knows t.served) files in
  let files = List.map read others in
  let is_known file = Side.knows t.server file && Side.knows t.browser file in
  if t.is_behind || not (List.for_all is_known files) then begin
    t.is_behind <- true;
    t.missed <- served @ others @ t.missed;
    `Unknown
  end
  else begin
    if served <> [] then Served.save t.served served;
    (* a sheet or a picture changes nothing for the compiler, and what is wrong is still wrong: that is an answer as well *)
    if t.since = None then t.since <- Some (Unix.gettimeofday ());
    if files <> [] then begin
      Side.save t.server files;
      Side.save t.browser files;
      step_both t
    end;
    if Side.is_renamed t.server && has_other_scripts t then begin
      t.is_behind <- true;
      t.missed <- served @ List.map fst files @ t.missed;
      `Unknown
    end
    else `Begun
  end

(* what is compiled, how, and with which packages *)
let says_how file = List.mem (Filename.basename file) [ "dune"; "dune-project"; "dune-workspace"; "app.dune" ] || List.mem (Filename.extension file) [ ".opam"; ".inc" ]

let is_outgrown t = List.exists says_how t.missed || Served.scripts_there t.places <> t.scripts

let program (t : t) = t.program
let served (t : t) = t.served
let table_of keys = let table = Hashtbl.create 64 in List.iter (fun key -> Hashtbl.replace table key ()) keys; table

(* the app as it is loaded, or the part of it that these are *)
let files (t : t) is_in =
  let modules = Side.modules t.server in
  let part = function
    | Program.Archive file -> [ (None, file) ]
    | Library objects -> List.map (fun id -> (Some id, Side.compiled t.server (Modules.about modules id))) (Program.in_order modules ~objects)
  in
  if fst t.order <> Modules.version modules then t.order <- (Modules.version modules, List.concat_map part t.program.own);
  List.filter_map (fun (id, file) -> if Option.fold ~none:true ~some:is_in id then Some file else None) (snd t.order)

let server t = files t (fun _ -> true)

let is_of_server (t : t) id = (Modules.about (Side.modules t.server) id).objects = (if t.home = "" then Shape.server else Filename.concat t.home Shape.server)

let concerned (t : t) files =
  let modules = Side.modules t.server and files = table_of files in
  Program.concerned modules (List.filter (fun id -> Hashtbl.mem files (Side.compiled t.server (Modules.about modules id))) (Modules.all modules))

let settled (t : t) ~working_on =
  let concerned = table_of (concerned t working_on) in
  files t (fun id -> not (is_of_server t id || Hashtbl.mem concerned id))

let tests ?(whole = false) (t : t) which =
  let modules = Side.modules t.server in
  let is_test id = Program.has_tests modules id && not (is_of_server t id) in
  let looked_at = match which with `All -> Modules.all modules | `Concerned_by files -> concerned t files in
  let ids = List.filter is_test looked_at in
  if ids = [] then None
  else begin
    let abouts = List.map (Modules.about modules) ids in
    let libraries = List.sort_uniq compare (List.map (fun (about : Modules.about) -> Program.library about.objects) abouts) in
    let is_loaded = match which with
      (* the server itself would start *)
      | `All -> fun id -> not (is_of_server t id)
      | `Concerned_by _ when whole -> fun id -> not (is_of_server t id)
      | `Concerned_by _ -> Hashtbl.mem (table_of (Program.with_needs modules ids)) in
    Some { files = files t is_loaded; only = (match which with `All -> [] | `Concerned_by _ -> List.map (fun (about : Modules.about) -> about.source) abouts); libraries }
  end

let related (t : t) file ~by =
  let modules = Side.modules t.server in
  let source id = (Modules.about modules id).source in
  let path = Side.in_app t.home file in
  match List.find_opt (fun id -> Some (source id) = path) (Modules.all modules) with
  | None -> []
  | Some id -> List.filter_map (fun other -> if other = id || (Modules.about modules other).is_folder then None else Some (if t.home = "" then source other else Filename.concat t.home (source other))) (by modules [ id ])

let users t file = related t file ~by:Program.concerned
let needs t file = related t file ~by:Program.with_needs

let waiting t = Pool.waiting t.pool
let is_working t = t.since <> None
let is_behind t = t.is_behind

let step (t : t) =
  List.iter (fun ((context, task), ending) -> Side.heard (if context = "default" then t.server else t.browser) task ending) (Pool.ended t.pool);
  step_both t;
  match t.since with
  | Some since when Side.is_done t.server && Side.is_done t.browser ->
    t.since <- None;
    let on_server = Side.wrong t.server in
    let also = List.filter (fun wrong -> not (List.mem wrong on_server)) (Side.wrong t.browser) in
    let made side = List.map (Side.compiled side) (Side.made side) in
    let browser = made t.browser in
    Served.compiled t.served browser;
    if on_server = [] && also = [] && Side.is_renamed t.browser then Served.renamed t.served;
    let warned = Side.warned t.server in
    let warned = warned @ List.filter (fun one -> not (List.mem one warned)) (Side.warned t.browser) in
    (* some of what was saved is dune's to build, so an error of here can be one that has just been repaired *)
    let wrong = if t.is_behind then [] else on_server @ also in
    Some { wrong; warned; server = made t.server; browser; ms = (Unix.gettimeofday () -. since) *. 1000. }
  | _ -> None

let agrees (t : t) =
  let missed = List.sort_uniq compare t.missed in
  t.is_behind <- false;
  t.missed <- [];
  let compared = List.concat_map (Side.agrees ~missed) [ t.server; t.browser ] in
  (* what still runs is about files that dune has built since *)
  t.since <- None;
  step_both t;
  compared @ Served.agrees t.served
