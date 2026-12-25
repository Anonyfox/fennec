let for_the_browser = ref false

let () =
  Ppxlib.Driver.add_arg "-browser" (Arg.Set for_the_browser)
    ~doc:"make the browser's copy of a file: without its parts for the server and what only they use"

let impl str = Fur_ppx_rules.component ?for_the_browser:(if !for_the_browser then Some [] else None) str
let () = Ppxlib.Driver.register_transformation "fur" ~impl
