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

let archives t = List.filter_map (function Archive file -> Some file | Library _ -> None) t.own @ t.packages @ t.for_tests

(* As dune goes: depth first, with those that nobody waits for from the last name to the first. What a module waits for is what it names and all that the interfaces of those lead to, by the names of the units. *)
let in_order t ~says ~objects =
  let ids = List.filter (fun id -> (Modules.about t id).objects = objects) (Modules.all t) in
  let is_in = Hashtbl.create 256 and seen = Hashtbl.create 256 in
  List.iter (fun id -> Hashtbl.replace is_in id ()) ids;
  let by name a b = String.compare (name a) (name b) in
  let unit id = (Modules.about t id).name in
  let named id file = List.filter (Hashtbl.mem is_in) (match (Modules.about t id).interface with None -> Modules.needs t id | Some _ -> Modules.meaning t id (says file)) in
  let of_code id = named id (Modules.about t id).source in
  let of_interface id = let about = Modules.about t id in named id (Option.value about.interface ~default:about.source) in
  (* those whose interfaces lead to nothing that is not there yet *)
  let settled = Hashtbl.create 256 in
  let rec go found id =
    if Hashtbl.mem seen id then found
    else begin
      Hashtbl.replace seen id ();
      let all = Hashtbl.create 16 in
      let rec reach id = if not (Hashtbl.mem all id || Hashtbl.mem settled id) then (Hashtbl.replace all id (); List.iter reach (of_interface id)) in
      List.iter reach (of_code id);
      let waits_for = List.of_seq (Hashtbl.to_seq_keys all) in
      let found = List.fold_left go found (List.sort (by unit) waits_for) in
      List.iter (fun id -> Hashtbl.replace settled id ()) waits_for;
      id :: found
    end
  in
  List.rev (List.fold_left go [] (List.rev (List.sort (by (Modules.full_name t)) ids)))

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
  said (in_order t ~says:(Fun.const []) ~objects:"o") = [ "styles"; "layout"; "money"; "order"; "paid"; "access" ]

let%test "all that a module comes to need is before it by name, as far as interfaces say it" =
  let order interface =
    let t, said, id = app [ ("address", []); ("basket", []); ("paper", [ "Address" ]); ("sale", [ "Basket"; "Paper" ]) ] in
    ignore (Modules.put t { (Modules.about t (id "paper")) with interface });
    said (in_order t ~says:(function "paper.ml" -> [ "Address" ] | _ -> []) ~objects:"o")
  in
  order None = [ "address"; "basket"; "paper"; "sale" ] && order (Some "paper.mli") = [ "basket"; "address"; "paper"; "sale" ]

let%test "a folder is before one whose name goes on" =
  let t = Modules.create () in
  let put area = Modules.put t { objects = "o"; name = "pages__" ^ area ^ "__Index"; within = [ "Pages"; "Pages__" ^ area ]; is_folder = false; source = area; interface = None } in
  List.iter (fun area -> ignore (put area)) [ "Area200"; "Area20"; "Area3" ];
  List.map (fun id -> (Modules.about t id).source) (in_order t ~says:(Fun.const []) ~objects:"o") = [ "Area3"; "Area200"; "Area20" ]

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
