type outcome = Fine | Wrong_types | Failed_test
type t = { name : string; budget_ms : int; file : string; change : int -> string -> string; outcome : outcome; shown : (string * (int -> string)) option }

(* a word of the file, and what stands there instead. One that is not there would be a save without a change *)
let put find repl n text =
  let changed = Fennec_dev.Scaffold.subst ~find ~repl:(Fennec_dev.Scaffold.subst ~find:"#" ~repl:(string_of_int n) repl) text in
  if changed = text then failwith ("no " ^ find ^ " in the file") else changed

let behind more n text = text ^ Fennec_dev.Scaffold.subst ~find:"#" ~repl:(string_of_int n) more

let all ~apps ~area:i =
  let at = Grown.folder i and app = Grown.app ~apps i and page = Grown.page ~apps i in
  let card j = Printf.sprintf "web/components/%s/card%d_%d.mlx" at i j in
  let flow = Printf.sprintf "workflows/%s/flow%d_1.ml" at i and item = Printf.sprintf "collections/%s/item%d.ml" at i in
  let save ?(outcome = Fine) ?shown name budget_ms file change = { name; budget_ms; file; change; outcome; shown = Option.map (fun (address, words) -> (address, fun n -> words ^ string_of_int n)) shown } in
  [ save "component, text" 100 (card 2) (put ">less<" ">less#<") ~shown:(page, "less");
    save "component within others, text" 100 (card 0) (put ">more<" ">more#<") ~shown:(page, "more");
    save "component, style" 100 (card 2) (put "gap: 1rem" "gap: #px");
    save "component, wrong type" 50 (card 2) (put "!count + amount" "!count ^ amount") ~outcome:Wrong_types;
    save "component, failed test" 100 (card 2) (put "size 3 = \"small\"" "size 3 = \"small#\"") ~outcome:Failed_test;
    save "workflow, text" 100 flow (put "\"refused: \"" "\"refused#: \"");
    save "workflow, comment" 50 flow (behind "\n(* # *)\n");
    save "workflow, wrong type" 50 flow (put "List.fold_left" "List.fold_right") ~outcome:Wrong_types;
    save "collection, text" 100 item (put "\" (\"" "\" #(\"");
    save "collection, new value" 300 item (behind "let more = #\nlet more# = more\n");
    save "page, text" 100 (Printf.sprintf "web/apps/%s/area%d/index.mlx" app i) (put "<h1>Area" "<h1>Now# Area") ~shown:(page, "Now");
    save "page with a form, text" 100 (Printf.sprintf "web/apps/%s/area%d/new.mlx" app i) (put ">Keep it<" ">Keep#<") ~shown:(page ^ "/new", "Keep");
    save "publication, order" 100 (Printf.sprintf "web/publications/%s/items_of%d.ml" at i) (put "value > 0" "value > #");
    save "server, comment" 100 "server.ml" (behind "(* # *)\n");
    save "server, wrong type" 50 "server.ml" (behind "let () = #\n") ~outcome:Wrong_types;
    save "theme" 100 "web/theme.css" (behind ":root { --more: #px }\n");
    save "new component" 100 (Printf.sprintf "web/components/%s/extra%d.mlx" at i) (behind "let make () = <p>extra #</p>\n");
    save "new page" 100 (Printf.sprintf "web/apps/%s/area%d/extra.mlx" app i) (behind "let view = <p>extra#</p>\n") ~shown:(page ^ "/extra", "extra") ]

let%test "each of them changes a file that is there, or makes one" =
  let files = Grown.files ~areas:3 ~apps:2 in
  List.for_all
    (fun save ->
      let before = Option.value (List.assoc_opt save.file files) ~default:"" in
      (before = "") = String.starts_with ~prefix:"new " save.name && save.change 7 before <> before)
    (all ~apps:2 ~area:2)
