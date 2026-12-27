(* What the warm test worker loads to run the tests that stand in a library: each library that it does not have itself, after those that it
   needs, and then the program that dune makes to run them.

   Who needs whom is in what [dune describe workspace] says. The worker has the closure of its preloaded libraries there, for it links all of
   them; so whatever an app depends on is loaded, and no list has to be kept. A project's library is built by dune, an installed one lies in
   its folder. *)

type lib = {
  name : string;           (* the PUBLIC name when it has one (fennec.bson) *)
  uid : string;
  local : bool;
  requires : string list;  (* dep uids *)
  source_dir : string;     (* e.g. _build/default/examples/site/web/store, or an install dir *)
  objs_name : string option;
      (* dune's INTERNAL library name — what its archive is called (bson.cma for fennec.bson) —
         read off its [.<name>.objs] include dir; None for an installed lib *)
}

(* [.../.bson.objs/byte] → Some "bson": dune keeps a library's objects in [.<internal name>.objs] *)
let objs_name_of dir =
  let parent = Filename.basename (Filename.dirname dir) in
  let n = String.length parent in
  if n > 6 && parent.[0] = '.' && String.sub parent (n - 5) 5 = ".objs" then Some (String.sub parent 1 (n - 6)) else None

(* parse the whole describe doc into its [library] entries (executables/dirs ignored) *)
let libs_of_describe text =
  match Csexp.parse text with
  | exception Failure _ -> []
  | workspace ->
    List.map
      (fun library ->
        let atom name = Csexp.atom name library and atoms name = Csexp.atoms name library in
        { name = atom "name"; uid = atom "uid"; local = atom "local" = "true"; requires = atoms "requires"; source_dir = atom "source_dir";
          objs_name = List.find_map objs_name_of (atoms "include_dirs") })
      (Csexp.records "library" workspace)

let starts_with ~prefix s =
  let lp = String.length prefix in
  String.length s >= lp && String.sub s 0 lp = prefix

type t = {
  cmas : string list;
  cmo : string;
}

type error =
  | Unknown_lib of string
  | No_archive of string
  | No_describe

let error_to_string = function
  | Unknown_lib l -> Printf.sprintf "library %S is not in the dune graph" l
  | No_archive l -> Printf.sprintf "installed library %S has no single bytecode archive to load" l
  | No_describe -> "dune describe produced no libraries"

(* "" for the root of the project, which is where the library of most apps is *)
let folder_of ~build_prefix (l : lib) =
  if l.source_dir ^ "/" = build_prefix then ""
  else if starts_with ~prefix:build_prefix l.source_dir then
    String.sub l.source_dir (String.length build_prefix) (String.length l.source_dir - String.length build_prefix)
  else l.source_dir

let cma_of ~build_prefix (l : lib) = Filename.concat (folder_of ~build_prefix l) (Option.value l.objs_name ~default:l.name ^ ".cma")

(* Every app of a workspace has a library [app], and means its own: of several with one name it is the one with the most folders in common *)
let nearest ~build_prefix ~target libs =
  let folders path = String.split_on_char '/' path in
  let rec common = function a :: first, b :: second when a = b -> 1 + common (first, second) | _ -> 0 in
  (* and of those the outer one: a deeper folder with no more in common is another app *)
  let nearness lib = let its = folders (folder_of ~build_prefix lib) in (common (its, folders target), - (List.length its)) in
  List.fold_left (fun best lib -> match best with Some known when nearness known >= nearness lib -> best | _ -> Some lib) None libs

(* An installed library's bytecode archive, from its install dir: the single [.cma] there, or the one
   named after the library's last path segment when the dir holds several. A dir with none has no code
   to load (a meta/umbrella package) — nothing to do. *)
let on_disk dir = match Sys.readdir dir with names -> Array.to_list names | exception Sys_error _ -> []

let installed_archive ~files (l : lib) =
  let leaf = match String.rindex_opt l.name '.' with Some i -> String.sub l.name (i + 1) (String.length l.name - i - 1) | None -> l.name in
  match List.filter (fun f -> Filename.check_suffix f ".cma") (files l.source_dir) with
  | [] -> `Nothing
  | [ one ] -> `Archive (Filename.concat l.source_dir one)
  | several when List.mem (leaf ^ ".cma") several -> `Archive (Filename.concat l.source_dir (leaf ^ ".cma"))
  | _ -> `Ambiguous

(* dune calls the program [t], and its module [Main] *)
let runner_cmo runner = Filename.concat (Filename.dirname runner) ".t.eobjs/byte/dune__exe__Main.cmo"

exception Cannot of error

let derive ?(files = on_disk) ~build_prefix ~describe ~preloaded ~lib ~runner () =
  match libs_of_describe describe with
  | [] -> Error No_describe
  | libs -> (
    let by_uid = Hashtbl.create 256 and by_name = Hashtbl.create 256 in
    List.iter (fun l -> Hashtbl.replace by_uid l.uid l; Hashtbl.add by_name l.name l) libs;
    let named name = nearest ~build_prefix ~target:runner (Hashtbl.find_all by_name name) in
    (* a library after those that it needs, each once. What has no entry there is no code: a ppx, say *)
    let seen = Hashtbl.create 256 in
    let rec visit take l =
      if not (Hashtbl.mem seen l.uid) then begin
        Hashtbl.replace seen l.uid ();
        List.iter (fun uid -> Option.iter (visit take) (Hashtbl.find_opt by_uid uid)) l.requires;
        take l
      end
    in
    List.iter (fun name -> Option.iter (visit ignore) (named name)) preloaded;
    let cmas = ref [] in
    let load l =
      if l.local then cmas := cma_of ~build_prefix l :: !cmas
      else
        match installed_archive ~files l with
        | `Archive archive -> cmas := archive :: !cmas
        | `Nothing -> ()
        | `Ambiguous -> raise (Cannot (No_archive l.name))
    in
    match visit load (match named lib with Some l -> l | None -> raise (Cannot (Unknown_lib lib))) with
    | () -> Ok { cmas = List.rev !cmas; cmo = runner_cmo runner }
    | exception Cannot why -> Error why)

let objects t = t.cmas @ [ t.cmo ]

(* what dune says of a library, as far as it matters here; its uid is its name, unless it is [called] another *)
let%fixture library ?(local = true) ?objects ?called name dir requires =
  let is field value = Csexp.List [ Atom field; value ] and all names = Csexp.List (List.map (fun name -> Csexp.Atom name) names) in
  let include_dirs = match objects with Some name -> [ Printf.sprintf "%s/.%s.objs/byte" dir name ] | None -> [] in
  Csexp.List
    [ Atom "library";
      List
        [ is "name" (Atom (Option.value called ~default:name)); is "uid" (Atom name); is "local" (Atom (string_of_bool local)); is "requires" (all requires);
          is "source_dir" (Atom dir); is "include_dirs" (all include_dirs) ] ]

let%fixture graph libraries = Csexp.to_string (List libraries)
let%fixture build_prefix = "/my projects/x/_build/describe.noindex/default/"
let%fixture project ?objects ?called name dir = library ?objects ?called name (build_prefix ^ dir)
let%fixture installed () = library ~local:false

let%fixture runner folder lib = Printf.sprintf "%s/.%s.inline-tests/inline-test-runner.exe" folder lib
let%fixture chain ?files ?(preloaded = []) ?(folder = "den") lib libraries =
  Result.map (fun t -> t.cmas) (derive ?files ~build_prefix ~describe:(graph libraries) ~preloaded ~lib ~runner:(runner folder lib) ())

(* an app with two libraries of its own, on a framework that stands on something installed *)
let%fixture den () =
  [ project "app" "den" [ "money"; "fennec" ]; project "money" "den/vendor/money" [ "fennec.fur" ];
    project "fennec" "fennec" [ "fennec.fur" ]; project "fennec.fur" "fennec/fur" [ "fmt" ]; installed () "fmt" "/opam/fmt" [] ]

let%test "each after what it needs, without what the worker has; then the program that runs the tests" =
  chain ~preloaded:[ "fennec" ] "app" (den ()) = Ok [ "den/vendor/money/money.cma"; "den/app.cma" ]
  && chain ~preloaded:[ "fennec.fur" ] "app" (den ()) = Ok [ "den/vendor/money/money.cma"; "fennec/fennec.cma"; "den/app.cma" ]
  && chain ~preloaded:[ "app" ] "app" (den ()) = Ok []
  && Result.map objects (derive ~build_prefix ~describe:(graph (den ())) ~preloaded:[ "app" ] ~lib:"app" ~runner:(runner "den" "app") ())
     = Ok [ "den/.app.inline-tests/.t.eobjs/byte/dune__exe__Main.cmo" ]

let%test "an archive has the name that a library has for dune, not the public one" =
  chain "app" [ project "fennec.bson" "data/bson" [] ~objects:"bson"; project "app" "den" [ "fennec.bson" ] ~objects:"app" ]
  = Ok [ "data/bson/bson.cma"; "den/app.cma" ]

let%test "an installed library is loaded from its folder, where there is no doubt which archive it is" =
  let files = function "/opam/one" -> [ "one.cma" ] | "/opam/ext" -> [ "META"; "other.cma"; "sub.cma" ] | "/opam/two" -> [ "a.cma"; "b.cma" ] | _ -> [] in
  let on name dir = chain ~files "app" [ installed () name dir []; project "app" "den" [ name ] ] in
  on "one" "/opam/one" = Ok [ "/opam/one/one.cma"; "den/app.cma" ]
  && on "ext.sub" "/opam/ext" = Ok [ "/opam/ext/sub.cma"; "den/app.cma" ]
  && on "nothing" "/opam/nothing" = Ok [ "den/app.cma" ]
  && on "two" "/opam/two" = Error (No_archive "two")

let%test "of two apps in one workspace each has its own library app" =
  let app folder = project (folder ^ ":app") folder [] ~called:"app" in
  List.for_all (fun folder -> chain ~folder "app" [ app "den"; app "den/shop"; app "shop" ] = Ok [ folder ^ "/app.cma" ]) [ "den"; "den/shop"; "shop" ]

let%test "an app that is the whole project" =
  let at_the_root name needs = library name (String.sub build_prefix 0 (String.length build_prefix - 1)) needs in
  chain ~folder:"." "app" [ at_the_root "app" [ "packages" ]; at_the_root "packages" [] ] = Ok [ "packages.cma"; "app.cma" ]

let%test "what dune does not know, and a dune that says nothing" =
  chain "nope" (den ()) = Error (Unknown_lib "nope")
  && List.for_all (fun describe -> derive ~build_prefix ~describe ~preloaded:[] ~lib:"app" ~runner:(runner "den" "app") () = Error No_describe) [ graph []; ""; "((root /x))" ]
