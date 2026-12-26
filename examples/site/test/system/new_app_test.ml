(* A project of its own, as somebody begins one: `fennec new`, then the code of its READMEs, each block in the file that it
   names, against an installed Fennec (what this workspace installs). *)

module E2e = Fennec_e2e.Make (Hunt)
module S = Hunt.System

let ( / ) = Filename.concat

(* the code blocks of a README, and for those that begin with [(* web/methods/add_note.mlx *)] the file *)
let blocks text =
  let rec from at =
    match Str.search_forward (Str.regexp_string "```ocaml\n") text at with
    | exception Not_found -> []
    | start ->
        let start = start + String.length "```ocaml\n" in
        let stop = Str.search_forward (Str.regexp_string "```") text start in
        String.sub text start (stop - start) :: from (stop + 3)
  in
  from 0

let file_of code = if Str.string_match (Str.regexp "(\\* \\([a-z_/]+\\.mlx?\\) \\*)\n") code 0 then Some (Str.matched_group 1 code) else None

let replaced ~by what text =
  match Str.split_delim (Str.regexp_string what) text with
  | [ before; after ] -> before ^ by ^ after
  | _ -> failwith (Printf.sprintf "%S does not stand there once" what)

let%system "the code in the READMEs of a new project builds and serves, in a folder of any name" = fun sb ->
  ignore (S.succeed sb ~cwd:(E2e.root ()) ~timeout:600. [ "dune"; "build"; "@install" ]);
  let installed = E2e.root () / "_build/install/default" in
  (* what an opam switch does for the libraries that are installed in it *)
  let env =
    [ ("OCAMLPATH", installed / "lib"); ("CAML_LD_LIBRARY_PATH", installed / "lib/stublibs"); ("PATH", (installed / "bin") ^ ":" ^ Sys.getenv "PATH") ]
  in
  let fennec = installed / "bin/fennec" in
  let home = "my foxes 100%?" in
  let project = S.dir sb / home / "hare" in
  Sys.mkdir (S.dir sb / home) 0o755;
  let said = S.succeed sb ~env ~cwd:(S.dir sb / home) [ fennec; "new"; "hare" ] in
  S.check "no word of another version" (not (S.contains said "warning"));
  let read file = S.read sb (home / "hare" / file) and write file text = S.write sb (home / "hare" / file) text in
  let code = blocks (read "README.md") @ blocks (read "collections/README.md") in
  let files = List.filter_map (fun code -> Option.map (fun file -> (file, code)) (file_of code)) code in
  S.check "a form, a collection, a method and a component" (List.length files = 4);
  List.iter (fun (file, code) -> write file code) files;
  let mount = List.find (fun code -> S.contains code "Paw.form") code in
  read "server.ml"
  |> replaced "  |> Paw.app" ~by:(mount ^ "  |> Paw.app")
  |> replaced "let setup () = ()" ~by:"let setup () = Pulse.publish Note.collection"
  |> write "server.ml";
  read "web/apps/main/index.mlx" |> replaced "<Counter />" ~by:"<Counter />\n    <Notes />" |> write "web/apps/main/index.mlx";
  let port = S.free_port sb in
  let dev = S.spawn sb ~env:(("TMPDIR", S.dir sb) :: env) ~cwd:project [ fennec; "dev"; "--port"; string_of_int port ] in
  (* the project lies in the scenario's folder: when that is removed, nobody may be building there any more *)
  Fun.protect ~finally:(fun () -> S.signal dev Sys.sigint; ignore (S.wait_exit dev ())) @@ fun () ->
  let says what = S.contains (S.output dev) what in
  S.wait_until ~timeout:240. (fun () -> List.exists says [ "· watching "; "build failed"; "does not stay up" ] || not (S.alive dev));
  S.check "it builds and starts" (says "· watching hare");
  let page path = S.request port path in
  S.check "the live list is on the page" (S.contains (page "/").body "A note");
  S.check "the form asks for an address" (S.contains (page "/contact").body "type=\"email\"");
  let bundle = (page "/_apps/main/main.js").body in
  S.check "the browser knows the method" (S.contains bundle "add_note");
  S.check "and gets no source of the project" (not (S.contains bundle "sourceMappingURL=data:"));
  (* the other commands, from a folder inside of the app *)
  let from_below args = S.succeed sb ~env:(("TMPDIR", S.dir sb) :: env) ~cwd:(project / "web/components") ~timeout:300. (fennec :: args) in
  let asked phrase = from_below [ "console"; "--port"; string_of_int port; "--eval"; phrase ] in
  S.check "the console knows Fennec, Paw and the app" (S.contains (asked "Fennec.sleep 0.; ignore Paw.get; Note.create { Note.id = \"\"; text = \"from the console\"; at = 0. }") "text = \"from the console\"");
  S.check "and has the data of the dev server" (S.contains (page "/").body "from the console");
  ignore (from_below [ "test"; "new"; "http"; "hello" ]);
  S.check "the tests are the app's" (S.contains (from_below [ "test"; "http" ]) "1 suite passed");
  S.check "which has all that they leave" (List.sort compare (Array.to_list (Sys.readdir (project / "web/components"))) = [ "counter.mlx"; "dune"; "notes.mlx"; "welcome.mlx" ])
