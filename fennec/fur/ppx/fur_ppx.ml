(* One process for all that a file of an app needs: what fur.ppx does, the kinds of files that Fennec adds to it, tests, queries
   and [[@@deriving collection]]. *)

open Ppxlib
open Fur_ppx_rules

let for_the_browser = ref false
let handlers = ref false
let methods = ref false
let template = ref ""
let styles = ref ""

let () =
  Driver.add_arg "-data-client" (Stdlib.Arg.Set for_the_browser) ~doc:"make the browser's copy of a file: without its parts for the server and what only they use";
  Driver.add_arg "-conn-client" (Stdlib.Arg.Set for_the_browser) ~doc:"the same, for a file of web/handlers/";
  Driver.add_arg "-handler" (Stdlib.Arg.Set handlers) ~doc:"the files are those of web/handlers/";
  Driver.add_arg "-handler-template" (Stdlib.Arg.Set_string template) ~doc:"PATH the document around every page, unless its file has a [let template]";
  Driver.add_arg "-handler-styles" (Stdlib.Arg.Set_string styles) ~doc:"PATH the styles in it, unless its file has a [let styles]";
  Driver.add_arg "-method" (Stdlib.Arg.Set methods) ~doc:"the files are those of web/methods/"

let parts = [ Method_file.by_hand ]

let lowered str =
  let browser = !for_the_browser in
  let has name = List.exists (Tree.defines name) str in
  let leave_out ~always str = if browser then For_the_server.leave_out ~parts ~always ~others:`Leaves str else str in
  let file ~signals lower_file =
    let scope, str = Style.take str in
    lower ~scope ~signals (lower_file str)
  in
  let chrome = { Chrome.template = !template; styles = !styles } in
  if !methods then
    (* a plain .ml beside the methods is a helper of the server's *)
    let is_method = Filename.check_suffix (Tree.file str) ".mlx" in
    (* it is the server's OCaml, where [!] reads a ref *)
    file ~signals:false (fun str -> leave_out ~always:[ Tree.name_of_file str ] (if is_method then Method_file.lower str else str))
  else if !handlers && has "load" then file ~signals:true (fun str -> leave_out ~always:[ "boot" ] (Handler_file.lower ~browser ~chrome str))
  else if !handlers && has "submit" then file ~signals:true (Form_file.lower ~browser ~chrome)
  else component ?for_the_browser:(if browser then Some parts else None) str

let _ = Collection_deriver.deriver

let () =
  Driver.register_transformation "fennec"
    ~impl:(fun str -> Hunt_ppx_rules.doctests (lowered str))
    ~rules:(Hunt_ppx_rules.rules @ Burrow_ppx_rules.Queries.rules)
