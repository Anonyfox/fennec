(* the browser's side of the app whose server is built in [folder] *)
let across folder =
  let rec from before = function
    | "_build" :: "default" :: app -> Some (List.rev_append before ("_build" :: "browser" :: app))
    | "_build" :: own :: "default" :: app -> Some (List.rev_append before ("_build" :: own :: "browser" :: app))
    | part :: rest -> from (part :: before) rest
    | [] -> None
  in
  Option.map (String.concat "/") (from [] (String.split_on_char '/' folder))

let%test "what is built for the browser is beside what is built for the server, in dune's build folder and in one of ours" =
  across "/w/_build/default/examples/chat" = Some "/w/_build/browser/examples/chat"
  && across "/w/_build/fastdev.noindex/default" = Some "/w/_build/fastdev.noindex/browser"
  && across "/default/w/_build/default/default/a" = Some "/default/w/_build/browser/default/a"
  && across "/srv/app" = None

let web_root ~name server =
  let folder = Filename.dirname server in
  let beside = Filename.concat folder name in
  if Sys.file_exists beside then beside else Filename.concat (Option.value (across folder) ~default:folder) name
