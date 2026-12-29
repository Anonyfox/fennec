let path = ".fennec/app.dune"

let flags side = Printf.sprintf "(flags ((:standard \\ -g) -no-keep-locs (:include %sside.flags)))" side
let server = "(enabled_if (= %{context_name} default))"
let browser = "(enabled_if (= %{context_name} browser))"
let ppx = "(preprocess (pps fennec.fur.ppx fennec.pulse.workflow.ppx fennec.untested -- -app))"

let constant file ~for_the_server ~for_the_browser =
  let rule condition text = Printf.sprintf "(rule (target %s) %s (action (write-file %s \"%s\\n\")))" file condition file text in
  rule server for_the_server ^ "\n" ^ rule browser for_the_browser

(* A library with the name [side] for each side, in a folder of its own: two of one name in one folder are too much for dune. *)
let side name condition libraries = Printf.sprintf "(subdir _side/%s (library (name side) (modules) %s (libraries %s)))" name condition libraries

let translated name condition command library =
  Printf.sprintf
    "(subdir _side/texts/%s (rule (target fennec_translated.ml) %s (deps (source_tree ../../../texts)) (action (run %%{bin:fennec} app-files %s ../../../texts)))\n\
    \ (library (name fennec_translated) (modules fennec_translated) %s (libraries %s) (library_flags (-linkall))))"
    name condition command condition library

(* what of Fennec an app has on the server *)
let framework =
  [ "fennec"; "fennec.fur"; "fennec.fur.form"; "fennec.fur.handler"; "fennec.names"; "fennec.bson"; "fennec.pulse.sift"; "fennec.pulse.live";
    "fennec.pulse.live.client"; "fennec.pulse.method"; "fennec.pulse.workflow"; "fennec.accounts"; "fennec.accounts.client"; "fur.server" ]

let of_server = String.concat " " ("packages" :: "fennec_private" :: "fennec_translated" :: framework)

let of_browser =
  "packages fennec_translated fennec.fur fennec.fur.form fennec.fur.handler fennec.names fennec.bson fennec.pulse.sift fennec.pulse.live.client fennec.pulse.method \
   fennec.accounts.client fur.client"

(* `fennec test http` and the like start one program for all files of such a folder. *)
let suites cut =
  Printf.sprintf
    "(subdir test/%s (rule (target run.ml) %s (action (write-file run.ml \"let () = Hunt.main ()\\n\")))\n\
    \ (library (name %s_suites) (modules :standard \\ run) %s (libraries packages hunt fennec.e2e str) (library_flags (-linkall)) (preprocess (pps hunt.ppx)))\n\
    \ (executable (name run) (modules run) %s (libraries %s_suites)))"
    cut server cut server server cut

let text =
  String.concat "\n"
    [ "; Written by `fennec`, the same in every app. What an app has of its own stands in ../dune.";
      "";
      "(dirs " ^ String.concat " " Fennec_layout.Place.folders ^ " _web _side)";
      "(include_subdirs unqualified)";
      "(data_only_dirs public private texts)";
      "(subdir public (include_subdirs no))";
      "(subdir private (include_subdirs no))";
      "(subdir texts (include_subdirs no))";
      "(subdir test (include_subdirs no))";
      "(subdir vendor (include_subdirs no))";
      "(subdir _side (include_subdirs no))";
      "";
      "; `fennec dev` builds without debug information, which linking would write anew with every edit, and each library by itself for the";
      "; browser, as dune does it only in its own profile. A source map would have nothing to map to.";
      "(env (fastdev (ocamlc_flags (:standard \\ -g))";
      " (js_of_ocaml (compilation_mode separate) (sourcemap no) (flags (:standard --no-source-map)))))";
      "";
      "; for which side something is compiled. By itself, since the facts below are made anew with every edit, and what waits for them starts later.";
      "; All of the server's runs, also what nobody names: a schedule, a reaction. A page has only what it names, and what its functions for";
      "; the server have left behind is no mistake of anybody.";
      constant "fennec.side" ~for_the_server:"server" ~for_the_browser:"browser";
      "; which components the browser has nothing of, since only the server draws them. That is the same after nearly every edit";
      "(rule (target fennec.unseen) " ^ server ^ " (action (write-file fennec.unseen \"\")))";
      constant "link.flags" ~for_the_server:"(-linkall)" ~for_the_browser:"()";
      constant "side.flags" ~for_the_server:"()" ~for_the_browser:"(-w -a)";
      "";
      "; what is made of the names of all files, and of the first lines of layouts and pages";
      "(rule (targets fennec.facts shared.ml paths.ml frames.ml routes.ml routes.mli) " ^ server;
      " (deps server.ml (source_tree texts) (source_tree collections) (source_tree lib) (source_tree workflows) (source_tree services) (source_tree migrations) (source_tree seed) (source_tree web) \
       (glob_files public/*))";
      " (action (run %{bin:fennec} app-files server)))";
      "(rule (targets fennec.facts fennec.unseen shared.ml paths.ml) " ^ browser;
      " (deps (glob_files texts/*.po) (source_tree collections) (source_tree lib) (source_tree workflows) (source_tree services) (source_tree migrations) (source_tree seed) (source_tree web) \
       (glob_files public/*))";
      " (action (run %{bin:fennec} app-files browser)))";
      "(rule (target styles.ml) " ^ server ^ " (deps (source_tree web)) (action (run %{bin:fennec} app-files styles)))";
      "";
      "; the files of private/ are in the program";
      "(subdir _side/private (rule (target fennec_private.ml) " ^ server ^ " (deps (source_tree ../../private)) (action (run %{bin:fennec} app-files private ../../private)))";
      " (library (name fennec_private) (modules fennec_private) " ^ server ^ " (libraries fennec) (library_flags (-linkall))))";
      "; and what texts/ translates: all of it on the server, and in a page what comes with it";
      translated "server" server "texts" "fennec";
      translated "browser" browser "texts-in-pages" "fennec.texts.browser";
      "; a library with the name [server_packages] is what only the server has from opam: the driver of a printer, what asks a language model";
      side "server" server (of_server ^ " (select server.packages from (server_packages -> server.some.packages) (-> server.none.packages))");
      "(subdir _side/server (rule (write-file server.some.packages \"\")) (rule (write-file server.none.packages \"\")))";
      side "browser" browser of_browser;
      "";
      "; a release is in production wherever it lies. The server is linked with this first, before anything asks";
      "(subdir _side/released";
      " (rule (target fennec_released.ml) (enabled_if (and (= %{context_name} default) (= %{profile} release)))";
      "  (action (write-file fennec_released.ml \"let () = Paw.Setting.released ()\\n\")))";
      " (rule (target fennec_released.ml) (enabled_if (or (= %{context_name} browser) (<> %{profile} release))) (action (write-file fennec_released.ml \"\")))";
      " (library (name fennec_released) (modules fennec_released) " ^ server ^ " (libraries paw) (library_flags (-linkall))))";
      "";
      "; all modules that others can name";
      "(library (name app) (wrapped false) (modules :standard \\ server routes assets console) (library_flags (:include link.flags)) (libraries side)";
      " (inline_tests (backend hunt.ppx) " ^ server ^ ") (instrumentation (backend hunt.ppx)) " ^ ppx ^ " (preprocessor_deps fennec.side fennec.unseen) " ^ flags "" ^ ")";
      "; what has an address. Each app has names of its own";
      "(subdir web/apps (include_subdirs qualified)";
      " (library (name pages) (library_flags (:include ../../link.flags)) (libraries app side)";
      "  (inline_tests (backend hunt.ppx) " ^ server ^ ") (instrumentation (backend hunt.ppx)) " ^ ppx ^ " (preprocessor_deps ../../fennec.side ../../fennec.facts) " ^ flags "../../" ^ "))";
      "";
      "; what an empty database begins with while the app is developed and tested. Nothing else can name it, and a release is without it";
      "(subdir seed (include_subdirs unqualified) (library (name seeds) (enabled_if (and (= %{context_name} default) (<> %{profile} release))) (libraries app side) (library_flags (-linkall))";
      " (inline_tests (backend hunt.ppx)) (instrumentation (backend hunt.ppx)) " ^ ppx ^ " (preprocessor_deps ../fennec.side) " ^ flags "../" ^ "))";
      "(rule (write-file seeds.some.linked \"\"))";
      "(rule (write-file seeds.none.linked \"\"))";
      "";
      "; the scripts and stylesheets, and with public/ all that is served as a file";
      "(subdir _web (include_subdirs no))";
      "(subdir _web/made (rule (target dune.inc) " ^ browser;
      " (deps (source_tree ../../web) (glob_files ../../texts/*.po)) (action (run %{bin:fennec} app-files bundles ../..)))";
      " (rule (target dune.inc) " ^ server ^ " (action (write-file dune.inc \"\"))))";
      "(subdir _web/run (dynamic_include ../made/dune.inc))";
      "(rule (targets (dir webroot)) " ^ browser ^ " (deps (source_tree public) (glob_files _web/run/*.bc.js) (glob_files _web/run/*.css) (glob_files _web/run/*.vendor.js) (glob_files _web/run/*.texts.js))";
      " (action (run %{bin:fennec} app-files webroot)))";
      "";
      "; the server. A release has the files in it";
      "(rule (target web.path) " ^ server ^ " (action (run %{bin:fennec} app-files web-path %{env:DUNE_BUILD_DIR=})))";
      "(rule (target assets.ml) (enabled_if (and (= %{context_name} default) (= %{profile} release))) (deps %{read:web.path})";
      " (action (run %{bin:fennec} build -o %{read:web.path} --embed assets.ml)))";
      "(rule (target assets.ml) (enabled_if (or (= %{context_name} browser) (<> %{profile} release)))";
      " (action (write-file assets.ml \"let lookup (_ : string) : string option = None\\n\")))";
      "(rule (target routes.ml) " ^ browser ^ " (action (write-file routes.ml \"\")))";
      "(executable (name server) (modes byte exe) (modules server routes assets) " ^ server ^ " (libraries fennec_released app pages (select seeds.linked from (seeds -> seeds.some.linked) (-> seeds.none.linked))) " ^ ppx;
      " (preprocessor_deps fennec.side))";
      "(rule (target console.ml) (action (write-file console.ml \"let () = Fennec.console_run ()\\n\")))";
      "(executable (name console) (modes byte) (modules console) " ^ server ^ " (link_flags (-linkall)) (libraries app pages fennec.console.engine))";
      "";
      "(alias (name dev) (deps server.bc) " ^ server ^ ")";
      "; the tests that ask a running server, one program for each kind";
      suites "http";
      suites "browser";
      suites "system";
      "";
      "; What an app stands on, and nothing of the app itself. `fennec dev` begins with it when nothing is built yet, and compiles the app by itself.";
      "; The two empty programs have the packages of a page and of the islands made into scripts, and the empty library has what prepares each file made.";
      "(subdir _side/foundation (rule (write-file page.ml \"\")) (rule (write-file islands.ml \"\")) (rule (write-file prepared.ml \"\"))";
      " (library (name prepared) (modules prepared) (instrumentation (backend hunt.ppx)) " ^ ppx ^ " (preprocessor_deps ../../fennec.side))";
      " (executable (name page) (modes js) (modules page) " ^ browser ^ " (libraries side fur.client fennec.pulse.live.client.browser))";
      " (executable (name islands) (modes js) (modules islands) " ^ browser ^ " (libraries side fur.client)))";
      "(alias (name foundation) " ^ browser;
      " (deps fennec.side side.flags _side/foundation/prepared.pp.ml _side/foundation/page.bc.js _side/foundation/islands.bc.js (glob_files _web/run/*.ml) (glob_files _web/run/*.css) (glob_files _web/run/*.vendor.js) (glob_files _web/run/*.texts.js)))";
      "(alias (name foundation) " ^ server;
      " (deps fennec.side side.flags _side/foundation/prepared.pp.ml server.pp.ml server.pp.mli assets.pp.ml packages.cma _side/private/fennec_private.cma _side/texts/server/fennec_translated.cma _side/server/side.cma _side/released/fennec_released.cma))";
      "";
      "(alias (name pages) (deps webroot) " ^ browser ^ ")";
      "(alias (name dev) (deps (alias pages)) " ^ browser ^ ")";
      "(alias (name default) (deps (alias dev)))";
      "" ]

let read file = try In_channel.with_open_bin file In_channel.input_all with Sys_error _ -> ""

let renew app =
  let file = Filename.concat app path in
  read file <> text
  && begin
       (try Unix.mkdir (Filename.dirname file) 0o755 with Unix.Unix_error (EEXIST, _, _) -> ());
       Out_channel.with_open_bin file (fun out -> Out_channel.output_string out text);
       true
     end

(* also where the file is not there yet, as after a clone by somebody whose .gitignore has all of .fennec/ *)
let includes_it folder =
  List.exists (fun line -> String.trim line = "(include " ^ path ^ ")") (String.split_on_char '\n' (read (Filename.concat folder "dune")))

let rec renew_around ~root folder =
  if includes_it folder then ignore (renew folder)
  else if folder <> root && String.length folder > String.length root then renew_around ~root (Filename.dirname folder)

let%test "it is written into the app that somebody is in, when there is another text, and into nothing else" =
  Hunt_unit.with_files [ ("dune", ""); ("shop/dune", "(library (name packages))\n(include .fennec/app.dune)\n"); ("shop/web/apps/a.txt", "") ] @@ fun root ->
  let written folder = read (Filename.concat (Filename.concat root folder) path) in
  renew_around ~root root;
  let before = written "shop" in
  renew_around ~root (Filename.concat root "shop/web/apps");
  before = "" && written "shop" = text && written "." = "" && (not (renew (Filename.concat root "shop")))

(* The examples of Fennec have it as every app has. Dune does not look into a folder with a dot, so they are read where they lie. *)
let%test "the examples have the text of today" =
  let rec above folder = if Sys.file_exists (Filename.concat folder "examples") && Sys.file_exists (Filename.concat folder "fennec.opam") && not (String.ends_with ~suffix:"/default" folder) then Some folder
    else if Filename.dirname folder = folder then None else above (Filename.dirname folder) in
  match above (Sys.getcwd ()) with
  | None -> true
  | Some root ->
    let examples = Filename.concat root "examples" in
    let behind = List.filter (fun app -> includes_it (Filename.concat examples app) && read (Filename.concat (Filename.concat examples app) path) <> text) (Array.to_list (Sys.readdir examples)) in
    List.iter (Printf.printf "`fennec dev`, or any other command, in examples/%s writes its .fennec/app.dune anew\n") behind;
    behind = []

let%test "a component does not wait for what is made anew with every edit" =
  let stanzas = String.split_on_char '\n' text in
  let made = List.filter (fun line -> Hunt_unit.contains line "(rule (targets fennec.facts") stanzas in
  let rec app = function
    | line :: more :: _ when String.starts_with ~prefix:"(library (name app)" line -> line ^ more
    | _ :: rest -> app rest
    | [] -> ""
  in
  List.length made = 2
  && List.for_all (fun file -> Hunt_unit.contains (app stanzas) file && not (List.exists (fun rule -> Hunt_unit.contains rule file) made)) [ "fennec.side"; "link.flags"; "side.flags" ]
  && not (Hunt_unit.contains (app stanzas) "fennec.facts")
