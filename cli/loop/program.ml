type t = { ocamlc : string; packages : string list; stubs : string list; for_tests : string list; own : part list }
and part = Archive of string | Library of string

let ( / ) = Filename.concat
let at home path = if home = "" then path else home / path

(* A library that has tests gives the packages that they need, and the app's shared one always has the place for them. *)
let targets ~home = [ at home "server.bc"; at home ".app.inline-tests/inline-test-runner.exe" ]

(* web/apps/pages.cma is what web/apps/.pages.objs/byte makes *)
let library objects = let folder = Filename.dirname objects in let name = Filename.basename folder in (String.sub name 1 (String.length name - 6), Filename.dirname folder)
let archive_of objects = match library objects with name, "." -> name ^ ".cma" | name, folder -> folder / (name ^ ".cma")

let derive rules ~dune ~home =
  let linked target = Recipe.linked rules ~context:"default" ~target in
  match List.map linked (targets ~home) with
  | [ None; _ ] | [] | [ _ ] | _ :: _ :: _ :: _ -> failwith "dune has no server.bc for this app"
  | [ Some server; tests ] ->
    let whole path = if Filename.is_relative path then dune / "default" / path else path in
    let is_own path = Filename.is_relative path && (home = "" || String.starts_with ~prefix:(home ^ "/") path) in
    let own, packages = List.partition is_own server.archives in
    let libraries = List.map (fun (library : Shape.library) -> (archive_of (at home library.objects), at home library.objects)) Shape.libraries in
    let part archive = match List.assoc_opt archive libraries with Some objects -> Library objects | None -> Archive (whole archive) in
    let of_tests = Option.fold ~none:[] ~some:(fun (tests : Recipe.linked) -> tests.archives) tests in
    let for_tests = List.filter (fun archive -> not (is_own archive || List.mem archive packages)) of_tests in
    let stubs = List.concat_map (fun (linked : Recipe.linked) -> linked.stubs) (server :: Option.to_list tests) in
    { ocamlc = server.program; packages = List.map whole packages; stubs = List.sort_uniq compare (List.map whole stubs); for_tests = List.map whole for_tests; own = List.map part own @ [ Library (at home Shape.server) ] }

let missing t = List.filter (fun file -> not (Sys.file_exists file)) (List.filter_map (function Archive file -> Some file | Library _ -> None) t.own @ t.packages @ t.for_tests)

(* what it is called in its folder, behind the names of the folders: [area20] is before [area200], and [Area20__Index] would be behind [Area200__Index] *)
let full_name (about : Modules.about) =
  let folders = Modules.path about.within in
  if about.is_folder then folders
  else
    let before = match List.rev about.within with [] -> 0 | folder :: _ -> String.length folder + 2 in
    folders @ [ String.capitalize_ascii (String.sub about.name before (String.length about.name - before)) ]

(* depth first, with those that nobody waits for from the last name to the first: that is how dune goes *)
let sorted t ids =
  let named = List.sort compare (List.map (fun id -> (full_name (Modules.about t id), id)) ids) in
  let places = Hashtbl.create 256 and seen = Hashtbl.create 256 in
  List.iteri (fun place (_, id) -> Hashtbl.replace places id place) named;
  let by_name a b = Int.compare (Hashtbl.find places a) (Hashtbl.find places b) in
  let rec go found id =
    if Hashtbl.mem seen id then found
    else begin
      Hashtbl.replace seen id ();
      id :: List.fold_left go found (List.sort by_name (List.filter (Hashtbl.mem places) (Modules.needs t id)))
    end
  in
  List.rev (List.fold_left go [] (List.rev_map snd named))

let in_order t ~objects = sorted t (List.filter (fun id -> (Modules.about t id).objects = objects) (Modules.all t))

let reached next ids =
  let seen = Hashtbl.create 64 in
  let rec go id = if not (Hashtbl.mem seen id) then (Hashtbl.replace seen id (); List.iter go (next id)) in
  List.iter go ids;
  List.sort compare (List.of_seq (Hashtbl.to_seq_keys seen))

let concerned t = reached (Modules.needed_by t)
let with_needs t = reached (Modules.needs t)
let has_tests t id = List.exists (fun name -> name = "Hunt_unit" || name = "Hunt_prop") (Modules.names_of t id)

let%fixture app uses =
  let t = Modules.create () in
  let put (name, _) = Modules.put t { objects = "o"; name; within = []; is_folder = false; source = name ^ ".ml"; interface = None } in
  let ids = List.map put uses in
  List.iter2 (fun id (_, names) -> Modules.names t id names) ids uses;
  let said ids = List.map (fun id -> (Modules.about t id).name) ids and id name = Option.get (Modules.find t ~objects:"o" ~name) in
  (t, said, id)

let%fixture shop = [ ("access", [ "Order" ]); ("layout", []); ("money", []); ("order", [ "Layout"; "Money" ]); ("paid", [ "Order"; "Hunt_unit" ]); ("styles", []) ]

let%test "the order of dune" =
  let t, said, _ = app shop in
  said (in_order t ~objects:"o") = [ "styles"; "layout"; "money"; "order"; "paid"; "access" ]

let%test "a folder is before one whose name goes on" =
  let t = Modules.create () in
  let put area = Modules.put t { objects = "o"; name = "pages__" ^ area ^ "__Index"; within = [ "Pages"; "Pages__" ^ area ]; is_folder = false; source = area; interface = None } in
  List.iter (fun area -> ignore (put area)) [ "Area200"; "Area20"; "Area3" ];
  List.map (fun id -> (Modules.about t id).source) (in_order t ~objects:"o") = [ "Area3"; "Area200"; "Area20" ]

let%test "who has to be looked at after a change, and what that takes" =
  let t, said, id = app shop in
  let all = concerned t [ id "money" ] in
  let sort = List.sort compare in
  sort (said all) = [ "access"; "money"; "order"; "paid" ] && said (List.filter (has_tests t) all) = [ "paid" ] && sort (said (with_needs t [ id "paid" ])) = [ "layout"; "money"; "order"; "paid" ]

let%test "what is the same for every run, and what is the app" =
  let rule target run libraries = { Recipe.context = "default"; targets = [ target ]; folder = ""; run; libraries } in
  let rules =
    [ rule "examples/shop/server.bc" [ "ocamlc"; "/opam/unix.cma"; "fennec/fennec.cma"; "examples/shop/_side/private/p.cma"; "examples/shop/app.cma"; "examples/shop/web/apps/pages.cma"; "examples/shop/s.cmo" ] [ "fennec/dllc.so" ];
      rule "examples/shop/.app.inline-tests/inline-test-runner.exe" [ "ocamlopt"; "/opam/unix.cmxa"; "examples/shop/app.cmxa"; "/opam/clock.cmxa" ] [ "/opam/dlls/dllclock.so" ] ]
  in
  derive rules ~dune:"/p/_build" ~home:"examples/shop"
  = { ocamlc = "ocamlc"; packages = [ "/opam/unix.cma"; "/p/_build/default/fennec/fennec.cma" ]; for_tests = [ "/opam/clock.cma" ]; stubs = [ "/opam/dlls"; "/p/_build/default/fennec" ];
      own = [ Archive "/p/_build/default/examples/shop/_side/private/p.cma"; Library "examples/shop/.app.objs/byte"; Library "examples/shop/web/apps/.pages.objs/byte"; Library "examples/shop/.server.eobjs/byte" ] }
