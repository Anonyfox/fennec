module Side = Fennec_loop.Side
module Shape = Fennec_loop.Shape

let is_due (places : Side.places) ~files =
  let is_module file = Filename.extension file <> ".mli" && Option.fold ~none:false ~some:(fun file -> Shape.place file <> None) (Side.in_app places.home file) in
  let modules = List.length (List.filter is_module files) in
  let compiled (library : Shape.library) =
    let folder = List.fold_left Filename.concat places.dune [ "default"; places.home; library.objects ] in
    let is_one name = Filename.extension name = ".cmo" in
    Array.fold_left (fun n name -> if is_one name then n + 1 else n) 0 (try Sys.readdir folder with Sys_error _ -> [||])
  in
  2 * List.fold_left (fun n library -> n + compiled library) 0 Shape.libraries < modules

let%test_unit "an app is new until dune has compiled half of it" =
  Hunt_unit.with_files [ ("_build/default/shop/.app.objs/byte/card.cmo", ""); ("_build/default/shop/.app.objs/byte/card.cmi", "") ] (fun root ->
      let places : Side.places = { root; home = "shop"; dune = Filename.concat root "_build"; own = ""; rules = ""; fennec = "" } in
      let is_due files = is_due places ~files in
      let card = "shop/web/components/card.mlx" in
      Hunt_unit.check "one of one, and what is none of its modules" (not (is_due [ card; "shop/web/theme.css"; "shop/test/http/login.ml"; "lib/other.ml"; "shop/lib/money.mli" ]));
      Hunt_unit.check "one of three" (is_due [ card; "shop/lib/money.ml"; "shop/server.ml" ]))
