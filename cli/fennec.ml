(* The `fennec` command-line tool: a native asset bundler and the framework's dev + test CLI,
   sitting beside dune (which owns the build graph and is the sole watcher of source).

   Four user commands:
   - [build] bundles JS (esbuild) and CSS/SCSS (Lightning CSS + grass), statically linked via
     {!Fennec_buildkit} — one self-contained binary, engine chosen per input extension. It's a
     general-purpose bundler; in a Fennec project, dune rules call it.
   - [dev] runs the supervised livereload loop: discover the server (the executable calling
     [Fennec.serve], via {!Discover}), watch the build OUTPUTS, restart on a backend change, and
     hot-reload the client without a restart.
   - [test] runs and verifies the app — unit/http/browser/system tests plus doc-coverage
     ([fennec test docs]); delegates to {!Fennec_testcmd}.
   - [discover] answers task-shaped "what should I use?" questions from a source-generated
     framework snapshot.

   Plus plumbing not run by hand (listed under INTERNAL COMMANDS): [__esbuild-worker], the warm
   worker `fennec dev` spawns, and [gen-doctests], codegen a dune rule calls so .mli examples run
   under `fennec test`. *)

let version = Fennec_build_version.describe

module Discover = Fennec_dev.Discover (* server discovery now lives in the (tested) dev library *)

(* ---- small IO helpers (stdlib only) ---- *)

let read_file path =
  In_channel.with_open_bin path In_channel.input_all

let write_file path contents =
  Out_channel.with_open_bin path (fun oc -> Out_channel.output_string oc contents)

let rec mkdir_p dir =
  if dir = "" || dir = "." || dir = "/" || Sys.file_exists dir then ()
  else begin
    mkdir_p (Filename.dirname dir);
    (try Unix.mkdir dir 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ())
  end

let project_root dir = Option.value (Fennec_dev.Build_dir.workspace_root dir) ~default:dir

let human_size n =
  if n < 1024 then Printf.sprintf "%d B" n
  else if n < 1024 * 1024 then Printf.sprintf "%.1f KB" (float_of_int n /. 1024.)
  else Printf.sprintf "%.1f MB" (float_of_int n /. 1024. /. 1024.)

let lower_ext path =
  match Filename.extension path with
  | "" -> ""
  | e -> String.lowercase_ascii (String.sub e 1 (String.length e - 1))

(* ---- the build command ---- *)

type kind = Js | Css | Scss | Unknown

let classify path =
  match lower_ext path with
  | "js" | "mjs" | "cjs" | "jsx" | "ts" | "tsx" -> Js
  | "css" -> Css
  | "scss" | "sass" -> Scss
  | _ -> Unknown

(* Build one JS bundle's bytes. In dev, `fennec dev` exports FENNEC_ESBUILD_WORKER —
   a warm esbuild worker holding the context across rebuilds — so delegate to it for
   a fast incremental rebuild, falling back to the cold one-shot on ANY failure (no
   worker, dead socket, timeout, build/internal error). The two paths are
   byte-identical: the worker builds from the same options JSON. *)
let build_js ~entry ~format ~global_name ~external_ ~minify ~sourcemap ~banner =
  let cold () =
    Fennec_buildkit.Esbuild.build ~entry ~format ~global_name ~external_ ~minify ~sourcemap ~banner
      ()
  in
  match Sys.getenv_opt "FENNEC_ESBUILD_WORKER" with
  | None | Some "" -> cold ()
  | Some socket ->
    let opts_json =
      Fennec_buildkit.Esbuild.json_opts ~entry ~format ~global_name ~external_ ~minify ~sourcemap
        ~banner
    in
    ( match Esbuild_worker.client_build ~socket ~opts_json with
    | Some bytes -> bytes
    | None -> cold () )

(* One entry point -> one output file in [outdir]. JS bundles to ".js", CSS/SCSS
   emit ".css", keeping the input's base name unless [out_name] overrides it.
   Returns (out_path, byte length). *)
let build_one ~outdir ~minify ~format ~global_name ~external_ ~sourcemap ~banner ~out_name input =
  if not (Sys.file_exists input) then failwith (Printf.sprintf "input not found: %s" input);
  let base = Filename.remove_extension (Filename.basename input) in
  let out_ext, output =
    match classify input with
    | Js ->
      (".js", build_js ~entry:input ~format ~global_name ~external_ ~minify ~sourcemap ~banner)
    (* both path-aware so the entry is an ORDERING MANIFEST: @import (CSS, resolved by Lightning CSS's
       bundler — incl. @import "…" layer(…)) / @use (SCSS, grass) pull a dropped theme + partials in,
       in the order you write them, into ONE flat sheet (no runtime @imports). *)
    | Css -> (".css", Fennec_buildkit.Css.bundle_path ~minify input)
    | Scss -> (".css", Fennec_buildkit.Css.scss_path ~minify input)
    | Unknown ->
      failwith
        (Printf.sprintf "unsupported file type %S (expected .js/.ts/.jsx or .css/.scss)" input)
  in
  let filename = match out_name with Some n -> n | None -> base ^ out_ext in
  let out_path = Filename.concat outdir filename in
  mkdir_p (Filename.dirname out_path);
  write_file out_path output;
  (out_path, String.length output)

(* progress lines ("main.css -> ./supply.css 6.4 KB", "staged public -> webroot/") are for a human at a
   shell. Under dune (which sets INSIDE_DUNE for its actions) a successful build is silent, as dune's own
   rules are: dune prints an action's stdout on EVERY build, and the dev server would read the chatter as
   part of the next compiler error. Failures still go to stderr either way. *)
let say fmt = if Sys.getenv_opt "INSIDE_DUNE" <> None then Printf.ifprintf stdout fmt else Printf.printf fmt

let run inputs outdir minify format global_name external_ sourcemap banner banner_file out_name
    public embed includes stage =
  match inputs with
  | [] when public = [] && embed = None && includes = [] && stage = [] ->
    prerr_endline "fennec build: no input files given (try `fennec build --help`)";
    1
  | _ :: _ :: _ when out_name <> None ->
    prerr_endline "fennec build: --out-name requires exactly one input file";
    1
  | _ ->
    (try
       (* banner from --banner-file takes precedence over --banner *)
       let banner =
         match banner_file with
         | Some path ->
           if not (Sys.file_exists path) then
             failwith (Printf.sprintf "banner file not found: %s" path);
           read_file path
         | None -> banner
       in
       mkdir_p outdir;
       (* 1. build the bundle inputs into the output dir (the web root) *)
       List.iter
         (fun input ->
           let out_path, n =
             build_one ~outdir ~minify ~format ~global_name ~external_ ~sourcemap ~banner ~out_name
               input
           in
           say "  %-28s -> %-32s %s\n" input out_path (human_size n))
         inputs;
       (* 2a. copy pre-built bundle files (from sibling dune rules) into the web
          root, clash-checked *)
       List.iter
         (fun spec ->
           match Webroot.include_file ~outdir ~spec with
           | Ok () -> say "  include %-24s -> %s/\n" spec outdir
           | Error msg -> failwith msg)
         includes;
       (* 2a′. stage the js_of_ocaml bundles in the CWD into <outdir>/<prefix>/<name>/main.{js,css}
          — the data-driven glob form of --include, for a dune (dir) target over a tree-derived set *)
       List.iter
         (fun prefix ->
           Webroot.stage_bundles ~outdir ~prefix;
           say "  staged bundles           -> %s/%s/\n" outdir prefix)
         stage;
       (* 2b. stage public/ INTO the web root (after bundles, so clashes with a
          bundle output are caught and are hard errors) *)
       List.iter
         (fun dir ->
           match Webroot.stage_public ~outdir ~public_dir:dir with
           | Ok () -> say "  staged %-21s -> %s/\n" dir outdir
           | Error msg -> failwith msg)
         public;
       (* 3. optionally emit the prod embed module from the assembled web root *)
       (match embed with
       | Some file -> (
         match Webroot.emit_embed ~outdir ~out_file:file with
         | Ok n -> say "  embedded %d file(s) -> %s\n" n file
         | Error msg -> failwith msg)
       | None -> ());
       flush stdout;
       0
     with Failure msg ->
       prerr_endline (if Fennec_dev.Mistake.has_place msg then Fennec_dev.Mistake.explain msg else "fennec build: " ^ msg);
       1)

(* ---- cmdliner wiring ---- *)

open Cmdliner

let inputs_arg =
  let doc =
    "Entry files to build. Each is processed independently and written to the output \
     directory. The engine is picked from the extension: .js/.mjs/.cjs/.jsx/.ts/.tsx are \
     bundled with esbuild; .css is optimized and .scss/.sass are compiled with Lightning CSS \
     + grass."
  in
  (* may be empty when only --public/--embed are used (staging-only rule) *)
  Arg.(value & pos_all string [] & info [] ~docv:"INPUT" ~doc)

let outdir_arg =
  let doc = "Output directory (created if missing)." in
  Arg.(value & opt string "dist" & info [ "o"; "outdir" ] ~docv:"DIR" ~doc)

let no_minify_arg =
  let doc = "Disable minification. Production builds minify by default." in
  Arg.(value & flag & info [ "no-minify" ] ~doc)

let format_arg =
  let doc = "JavaScript output format: $(b,esm), $(b,iife), or $(b,cjs). Ignored for CSS." in
  Arg.(value & opt string "esm" & info [ "format" ] ~docv:"FMT" ~doc)

let global_name_arg =
  let doc =
    "Global variable name for the bundle's exports. Only meaningful with $(b,--format iife)."
  in
  Arg.(value & opt string "" & info [ "global-name" ] ~docv:"NAME" ~doc)

let external_arg =
  let doc =
    "Mark an import path as external (left unbundled). Repeatable, e.g. \
     $(b,--external react --external react-dom)."
  in
  Arg.(value & opt_all string [] & info [ "external" ] ~docv:"MODULE" ~doc)

let sourcemap_arg =
  let doc = "Emit an inline source map (JavaScript only)." in
  Arg.(value & flag & info [ "sourcemap" ] ~doc)

let banner_arg =
  let doc = "Text prepended verbatim to each JavaScript bundle (e.g. a license header)." in
  Arg.(value & opt string "" & info [ "banner" ] ~docv:"TEXT" ~doc)

let banner_file_arg =
  let doc =
    "Read the JavaScript banner from a file (e.g. a require-shim). Takes precedence over \
     $(b,--banner)."
  in
  Arg.(value & opt (some string) None & info [ "banner-file" ] ~docv:"FILE" ~doc)

let out_name_arg =
  let doc =
    "Output filename (within the output directory), instead of deriving it from the input. \
     Requires exactly one input."
  in
  Arg.(value & opt (some string) None & info [ "out-name" ] ~docv:"NAME" ~doc)

let public_arg =
  let doc =
    "Stage a static directory (e.g. $(b,public)) into the output directory, paths preserved, \
     AFTER the bundle inputs. A file that collides with a build output at the same path is a \
     hard error. The output directory becomes the web root (bundles + static, served together). \
     Repeatable — e.g. one tree for $(b,public) and one for the staged handler bundles."
  in
  Arg.(value & opt_all string [] & info [ "public" ] ~docv:"DIR" ~doc)

let embed_arg =
  let doc =
    "Emit an OCaml module ($(i,FILE)) mapping each file in the assembled output directory to its \
     bytes, for compile-time embedding into the binary (prod: a single self-contained \
     executable). Exposes $(b,lookup : string -> string option) and $(b,paths : string list)."
  in
  Arg.(value & opt (some string) None & info [ "embed" ] ~docv:"FILE" ~doc)

let include_arg =
  let doc =
    "Copy a pre-built file (a bundle produced by a sibling rule) into the web root at its \
     basename. Repeatable. A clash with another web-root file is a hard error."
  in
  Arg.(value & opt_all string [] & info [ "include" ] ~docv:"FILE" ~doc)

let stage_arg =
  let doc =
    "Stage the js_of_ocaml bundles in the CWD into the web root under $(i,PREFIX), each at its \
     canonical served layout ($(b,NAME.bc.js) → $(i,PREFIX)$(b,/NAME/main.js), $(b,NAME.css) → \
     $(b,main.css), $(b,NAME.vendor.js) → $(b,vendor.js)). The data-driven form of $(b,--include \
     src:dest): one native pass fans a whole, tree-derived bundle family out to its served paths, \
     for a dune $(b,(dir …)) target. Repeatable."
  in
  Arg.(value & opt_all string [] & info [ "stage" ] ~docv:"PREFIX" ~doc)

let build_term =
  let go inputs outdir no_minify format global_name external_ sourcemap banner banner_file out_name
      public embed includes stage =
    run inputs outdir (not no_minify) format global_name external_ sourcemap banner banner_file
      out_name public embed includes stage
  in
  Term.(
    const go $ inputs_arg $ outdir_arg $ no_minify_arg $ format_arg $ global_name_arg
    $ external_arg $ sourcemap_arg $ banner_arg $ banner_file_arg $ out_name_arg $ public_arg
    $ embed_arg $ include_arg $ stage_arg)

(* ONE discover slot, spliced into every task-facing subcommand's --help below. Whichever command you
   reach for first, the help tells you the discover tool exists and how to drive it — the tool is found
   from inside the CLI, never from an external readme. Mechanically one definition; change it once. *)
let discovery_man : Manpage.block list =
  [ `S "DISCOVERY";
    `P
      "Unsure which Fennec API a task needs? $(b,fennec discover \"<task>\") answers from the shipped, \
       source-generated snapshot — the public path, a source-backed example, and the next drill — \
       before you guess or grep. It is orientation for the pre-edit moment, not symbol lookup. Run \
       $(b,fennec discover) with no task to learn the tool itself.";
    `Pre "  fennec discover \"protect a route with basic auth\"";
    `Pre "  fennec discover --browse Paw          # explore a module surface";
    `Pre "  fennec discover --why api:Paw.Session.make" ]

let build_cmd =
  let doc = "Build JavaScript and CSS for production" in
  let man =
    [ `S Manpage.s_description;
      `P
        "Bundle and optimize JavaScript and CSS in a single pass. Every input is routed to the \
         right native engine by its file extension, so one command covers a whole project's \
         assets. All production optimizations (minification, tree-shaking, dead-code \
         elimination, CSS nesting/calc reduction) are on by default; the flags below tune or \
         disable them.";
      `S Manpage.s_examples;
      `P "Build an app's JS entry and stylesheet into ./dist:";
      `Pre "  fennec build src/main.ts styles/app.scss";
      `P "Unminified ESM with a source map into ./build:";
      `Pre "  fennec build -o build --no-minify --sourcemap src/main.ts";
      `P "An IIFE bundle exposing a global, leaving React external:";
      `Pre "  fennec build --format iife --global-name App --external react src/widget.jsx";
      `S "WEB ROOT";
      `P
        "The output directory ($(b,-o)) is the web root: bundle outputs and the staged \
         $(b,--public) tree live there together and are served at their paths. Each bundle is its \
         own $(b,build) invocation (a dune rule) with its own flags and $(b,--out-name) subpath — \
         dune is the bundle manifest. $(b,--public) stages a static tree in afterward (a clash \
         with a bundle output is fatal); $(b,--stage) fans the js_of_ocaml bundles in the CWD out \
         to their canonical served layout (the data-driven form of $(b,--include src:dest)); \
         $(b,--embed) bakes the assembled root into an OCaml module for a single self-contained \
         prod binary.";
      `P "Stage a static tree into the web root (dev):";
      `Pre "  fennec build src/main.ts --out-name app.js -o webroot";
      `Pre "  fennec build --public public -o webroot";
      `P "Fan a directory of jsoo app bundles out to /_apps/<name>/main.{js,css}:";
      `Pre "  fennec build --stage _apps -o served";
      `P "Same, plus embed the assembled root for prod:";
      `Pre "  fennec build --public public --embed webroot_assets.ml -o webroot" ]
  in
  Cmd.v (Cmd.info "build" ~doc ~man) build_term

(* `fennec release` — the deployable production build. Where `build` (above) bundles JS/CSS assets,
   `release` produces the whole shippable: it discovers the server, builds it native under the release
   profile (which bakes the web root into the binary), VERIFIES the two things a plain `dune build
   --profile release` lets fail silently — that the binary is prod-lean and that its web root actually
   embedded — then strips + stages it and prints the runtime deploy contract. One verified call into
   {!Fennec_release.Release.run}. *)
let release_cmd =
  let docker_arg =
    Arg.(value & flag & info [ "docker" ] ~doc:"Also write a runtime $(b,./Dockerfile) that copies + runs the staged binary.")
  in
  let no_strip_arg =
    Arg.(value & flag & info [ "no-strip" ] ~doc:"Do not $(b,strip) the staged binary (keep its debug sections).")
  in
  let check_arg =
    Arg.(
      value & flag
      & info [ "check" ]
          ~doc:"Build and verify only (prod-lean + an embedded web root); stage nothing and write nothing — a CI / pre-deploy gate.")
  in
  let target_arg =
    Arg.(
      value & opt_all string []
      & info [ "target" ] ~docv:"PLATFORM"
          ~doc:
            "Cross-build for a platform via Docker, e.g. $(b,linux/amd64) or $(b,linux/arm64) (repeatable, \
             or comma-separated). The binary lands in $(b,./dist/<os-arch>/). Omit to build for this host. \
             Only Linux targets are Docker-buildable; macOS/Windows need a native host or CI.")
  in
  let image_arg =
    Arg.(
      value & opt (some string) None
      & info [ "image" ] ~docv:"TAG"
          ~doc:"With $(b,--target), build a slim runtime Docker image tagged $(i,TAG) instead of a loose binary (a per-arch suffix is added for multiple targets).")
  in
  let build_image_arg =
    Arg.(
      value & opt (some string) None
      & info [ "build-image" ] ~docv:"IMG"
          ~doc:"The base image cross-builds compile inside (default a self-contained $(b,ocaml/opam) recipe). Point at a pre-baked image to skip the toolchain install — see the cross-build docs.")
  in
  let go outdir docker no_strip check targets image build_image =
    Fennec_release.Release.run { outdir; docker; strip = not no_strip; check_only = check; targets; image; build_image }
  in
  let doc = "Build, verify, and stage a production deployable" in
  let man =
    [ `S Manpage.s_description;
      `P
        "Produce the deployable production artifact in one verified step: discover the server (the one \
         $(b,Fennec.serve)), build it native under the $(b,release) profile — inline tests stripped, and \
         a web app's assets baked into the binary — then assert it is $(i,prod-lean) (links none of the \
         CDP/Chrome/yojson test machinery) and that its web root actually embedded, $(b,strip) it, and \
         stage it into $(b,./dist).";
      `P
        "The build itself is plain dune: $(b,dune build --profile release) yields the same binary. \
         $(b,fennec release) adds the parts that are easy to get wrong — the right incantation, the two \
         silent-failure checks above, and the runtime deploy contract: the deploy-specific environment \
         the binary needs (a $(b,MONGO_URL), the port). There is no mode flag to remember — the native \
         binary is production by default (Fennec keys dev/prod off bytecode-vs-native, not an env var).";
      `S Manpage.s_examples;
      `Pre "  fennec release                       # build, verify, strip, stage ./dist/<server>";
      `Pre "  fennec release --docker              # also emit a runtime Dockerfile";
      `Pre "  fennec release --check               # verify only (CI gate); stage nothing";
      `Pre "  fennec release --target linux/amd64  # cross-build (Docker) -> ./dist/linux-amd64/<server>";
      `Pre "  fennec release --target linux/amd64,linux/arm64 --image myapp:1   # deployable images";
      `S "CROSS-COMPILATION";
      `P
        "With $(b,--target) the build runs $(i,inside) a Docker image of the target platform (buildx) and \
         the result is extracted to $(b,./dist/<os-arch>/) — the robust path, since OCaml's native \
         cross-compilation with C stubs is impractical. Docker reaches $(b,linux/amd64) and \
         $(b,linux/arm64); macOS and Windows have no buildable containers, so build those on a native \
         host (a Mac makes the macOS binary directly) or a CI matrix. The first cross-build is slow (it \
         installs the toolchain and compiles every dependency); buildx caches layers, and \
         $(b,--build-image) can point at a pre-baked image to skip the toolchain install.";
      `S "WHAT SHIPS";
      `P
        "A single self-contained native binary, production by default. For a web app the JS/CSS/static \
         web root is embedded, so there is nothing else to deploy; an API/SSR-only server simply has no \
         web root. Run it with a $(b,MONGO_URL) (or none, for an in-memory backend) — no mode flag. \
         $(b,FENNEC_ENV=development) is available only if you want to run the native build in dev mode." ]
  in
  Cmd.v (Cmd.info "release" ~doc ~man)
    Term.(const go $ outdir_arg $ docker_arg $ no_strip_arg $ check_arg $ target_arg $ image_arg $ build_image_arg)

(* `fennec image` — local image processing (convert / resize / centre-crop / strip + favicons), powered
   by the vendored Rust image engine. A standalone tool: nothing here touches the Fennec framework. The
   typed core lives in the isolated [fennec_image] library; this is just the cmdliner shell. The flags
   parse straight into the typed [Format.t] / [Geometry.t] (via [Arg.conv]) so the rest stays total. *)
module Img = Fennec_image

let image_cmd =
  let format_conv =
    let parse s =
      match Img.Format.of_string s with
      | Some f -> Ok f
      | None -> Error (`Msg (Printf.sprintf "unknown image format %S (try jpg, png, gif, webp, or ico)" s))
    in
    Arg.conv ~docv:"FMT" (parse, fun ppf f -> Format.fprintf ppf "%s" (Img.Format.to_string f))
  in
  let geometry_conv =
    let parse s = match Img.Geometry.of_string s with Ok g -> Ok g | Error m -> Error (`Msg m) in
    let print ppf = function
      | Img.Geometry.Width w -> Format.fprintf ppf "%d" w
      | Img.Geometry.Height h -> Format.fprintf ppf "x%d" h
      | Img.Geometry.Box (w, h) -> Format.fprintf ppf "%dx%d" w h
    in
    Arg.conv ~docv:"GEOM" (parse, print)
  in
  let positionals = Arg.(value & pos_all string [] & info [] ~docv:"INPUT [OUTPUT]" ~doc:"Source image then optional output path; or $(b,favicon INPUT).") in
  let out_flag = Arg.(value & opt (some string) None & info [ "o"; "out" ] ~docv:"PATH" ~doc:"Output path (convert) or output directory (favicon); alternative to the OUTPUT positional.") in
  let format_arg =
    Arg.(
      value
      & opt (some format_conv) None
      & info [ "f"; "format" ] ~doc:"Output format ($(b,jpg)|$(b,png)|$(b,gif)|$(b,webp)|$(b,ico)); else inferred from the output extension.")
  in
  let resize_arg =
    Arg.(
      value
      & opt (some geometry_conv) None
      & info [ "r"; "resize" ] ~doc:"Resize: $(b,800) (width), $(b,x600) (height), or $(b,800x600) (box; aspect preserved).")
  in
  let fit_arg =
    Arg.(
      value
      & opt (enum [ ("contain", Img.Op.Contain); ("cover", Img.Op.Cover) ]) Img.Op.Contain
      & info [ "fit" ] ~doc:"For a $(b,WxH) box: $(b,contain) (fit inside, default) or $(b,cover) (fill + centre-crop).")
  in
  let quality_arg = Arg.(value & opt (some int) None & info [ "q"; "quality" ] ~docv:"N" ~doc:"Quality 1-100 for lossy formats (jpeg/webp); a sane per-format default otherwise.") in
  let strip_arg = Arg.(value & flag & info [ "s"; "strip" ] ~doc:"Drop metadata (EXIF / XMP / ICC).") in
  let convert ~input ~output ~format ~resize ~fit ~quality ~strip =
    match (match format with Some f -> Some f | None -> Option.bind output Img.Format.of_extension) with
    | None -> Printf.eprintf "fennec image: no output format — give an OUTPUT path with a known extension, or pass -f FORMAT\n%!"; 1
    | Some format ->
      let output = match output with Some o -> o | None -> Filename.remove_extension input ^ "." ^ Img.Format.extension format in
      let op = { Img.Op.resize; fit; quality; strip } in
      ( match Img.Engine.process_file ~input ~output ~format ~op with
        | Ok () -> Printf.printf "wrote %s\n%!" output; 0
        | Error e -> Printf.eprintf "fennec image: %s\n%!" e; 1 )
  in
  let favicon ~input ~dir =
    match Img.Engine.read_file input with
    | Error e -> Printf.eprintf "fennec image: %s\n%!" e; 1
    | Ok bytes -> (
      match Img.Favicon.generate ~input:bytes ~dir with
      | Error e -> Printf.eprintf "fennec image: %s\n%!" e; 1
      | Ok snippet -> Printf.printf "wrote the favicon set to %s/\n\nadd to your <head>:\n%s\n%!" dir snippet; 0)
  in
  (* ONE command, dispatching `favicon` off the first positional — so `fennec image in.jpg out.webp`
     just works (a cmdliner group's default term can't absorb positionals that look like a subcommand). *)
  let go positionals out_flag format resize fit quality strip =
    match positionals with
    | "favicon" :: rest -> (
      match rest with
      | input :: _ -> favicon ~input ~dir:(Option.value out_flag ~default:".")
      | [] -> Printf.eprintf "fennec image favicon: needs an INPUT image\n%!"; 1)
    | input :: rest ->
      let output = match out_flag with Some _ -> out_flag | None -> ( match rest with o :: _ -> Some o | [] -> None) in
      convert ~input ~output ~format ~resize ~fit ~quality ~strip
    | [] -> Printf.eprintf "fennec image: needs an INPUT (plus an OUTPUT path or -f FORMAT) — see `fennec image --help`\n%!"; 1
  in
  let doc = "Convert, resize, and optimize images — and build favicons" in
  let man =
    [ `S Manpage.s_description;
      `P
        "Local image processing, batteries included: convert between $(b,jpg)/$(b,png)/$(b,gif)/$(b,webp)/\
         $(b,ico), resize, centre-crop, and strip metadata — SVG input is rasterized at the requested \
         size (crisp at any size) — powered by a native engine linked into the \
         CLI, with no ImageMagick or node tooling to install. The output format comes from the OUTPUT \
         extension (or $(b,-f)).";
      `P
        "$(b,fennec image favicon INPUT) instead generates the favicon set (ico + apple-touch + PWA \
         192/512 + manifest) into $(b,-o DIR) and prints the $(b,<head>) snippet. Write it to the app's \
         $(b,public/) folder to serve the favicon: that tree is the web root $(b,Fennec.static) serves.";
      `S Manpage.s_examples;
      `Pre "  fennec image in.jpg out.webp                        # convert";
      `Pre "  fennec image hero.jpg hero.webp -r 1280 -q 80       # resize to 1280 wide, quality 80";
      `Pre "  fennec image in.png out.webp -r 800x600 --fit cover # fill + centre-crop";
      `Pre "  fennec image photo.jpg -f webp                      # -> photo.webp";
      `Pre "  fennec image logo.svg logo.png -r 512               # rasterize an SVG";
      `Pre "  fennec image favicon logo.svg -o public/            # the favicon set + <head> snippet" ]
  in
  Cmd.v (Cmd.info "image" ~doc ~man) Term.(const go $ positionals $ out_flag $ format_arg $ resize_arg $ fit_arg $ quality_arg $ strip_arg)

let dev_cmd =
  let target_arg =
    let doc = "Override the dune target(s) to build and watch (default: derived from the server)." in
    Arg.(value & opt (some string) None & info [ "target" ] ~docv:"TARGET" ~doc)
  in
  let exe_arg =
    let doc =
      "Path to the built server executable to run (under _build). Optional: with no path, the \
       server is discovered as the one executable that calls $(b,Fennec.serve)."
    in
    Arg.(value & pos 0 (some string) None & info [] ~docv:"SERVER_EXE" ~doc)
  in
  let assets_arg =
    let doc =
      "Name of the served web-root directory (a subdir of the server exe's build dir) whose \
       bundles drive client livereload. Default: $(b,webroot)."
    in
    Arg.(value & opt string "webroot" & info [ "assets" ] ~docv:"DIR" ~doc)
  in
  let dry_arg =
    let doc = "Print the discovered server (target/exe) and exit, without running." in
    Arg.(value & flag & info [ "dry-run"; "print" ] ~doc)
  in
  let clean_arg =
    let doc =
      "Run $(b,dune clean) before starting — a full rebuild from scratch. Off by default; use it \
       only to recover from a corrupt local $(b,_build) that a normal restart doesn't fix. For a \
       normal fennec app (deps installed via opam) this rebuilds only your app; in a workspace \
       with vendored dependencies it rebuilds those too, which is slow."
    in
    Arg.(value & flag & info [ "clean" ] ~doc)
  in
  let port_arg =
    let doc =
      "Base port for the dev server (default 4000). The host-routed gateway listens here and each \
       non-default endpoint gets the next port up. A distinct $(b,--port) runs a fully isolated \
       instance — useful for parallel worktrees/agents — since it shifts the whole port block."
    in
    Arg.(value & opt (some int) None & info [ "port" ] ~docv:"PORT" ~doc)
  in
  let mongo_arg =
    let doc =
      "Compatibility no-op. With $(b,MONGO_URL) unset, $(b,fennec dev) now generates a zero-config \
       $(b,burrow://) URL — a durable embedded database with a live mongosh-compatible endpoint, no \
       external process; an explicit $(b,MONGO_URL) always wins."
    in
    Arg.(value & flag & info [ "mongo" ] ~doc)
  in
  let agent_arg =
    let doc =
      "Emit a machine-readable agent event journal alongside the human application dev UI, AND install \
       the fastlane hook ($(b,fennec agent hook)) into every coding harness present on this machine \
       (Claude Code, Codex, Cursor, Vibe — their user-level config). The hook is idle while no dev \
       server runs; $(b,fennec agent detach) removes it. For a journal that touches no harness config, \
       use $(b,--agent-dir) instead."
    in
    Arg.(value & flag & info [ "agent" ] ~doc)
  in
  let attach_arg =
    let doc =
      "The same as $(b,--agent) (kept as an explicit spelling): the journal plus the fastlane hook in \
       every harness present. It writes user-level harness config, never repo files. Intended for \
       application development, not framework-internal monorepo work."
    in
    Arg.(value & flag & info [ "attach" ] ~doc)
  in
  let agent_dir_arg =
    let doc =
      "Write the agent event journal to DIR — and ONLY that: no harness config is touched (attach one \
       harness yourself with $(b,fennec agent attach --harness NAME)). With $(b,--agent) instead, the \
       journal lives in $(b,FENNEC_AGENT_DIR), else XDG state, scoped by project root."
    in
    Arg.(value & opt (some string) None & info [ "agent-dir" ] ~docv:"DIR" ~doc)
  in
  let debug_arg =
    let doc =
      "Build the dev loop with debug info ($(b,-g), the standard $(b,dev) profile) so exceptions carry \
       line-numbered backtraces, and the browser gets source maps, which have the text of all your \
       sources. Off by default: the fast loop omits $(b,-g), which is the bulk of the per-edit relink time."
    in
    Arg.(value & flag & info [ "debug" ] ~doc)
  in
  let console_arg =
    let doc =
      "Also open an interactive REPL pinned to the bottom of the dev feed (like $(b,iex -S mix \
       phx.server)): the dev loop streams above, you evaluate against the live app below. Builds and \
       runs the project's $(b,console) target (a sibling process sharing the backend on disk). Ctrl-D \
       leaves the REPL, Ctrl-C on its empty line ends $(b,fennec dev)."
    in
    Arg.(value & flag & info [ "console" ] ~doc)
  in
  let go target exe assets dry clean port mongo agent attach agent_dir debug console =
    (* fast by default (fastdev profile, no -g — see Build_dir); --debug restores -g backtraces. This is
       the one place the dev loop opts out of the standard `dev` build dir into its isolated one. *)
    Unix.putenv "FENNEC_DEV_PROFILE" (Fennec_dev.Build_dir.dev_loop_profile ~debug);
    (* --console: build the project's sibling `console.bc` (derived from the server exe path) and hand
       its path to the supervisor, which spawns it and weaves a REPL prompt into the dev UI. *)
    let console_bc_for ~ui ~root ~exe =
      if not console then None
      else
        let rel =
          let p = root ^ "/" in
          if String.length exe > String.length p && String.sub exe 0 (String.length p) = p then String.sub exe (String.length p) (String.length exe - String.length p) else exe
        in
        match String.split_on_char '/' rel with
        | "_build" :: _profile :: rest when rest <> [] ->
          let src = String.concat "/" (List.filteri (fun i _ -> i < List.length rest - 1) rest) in
          let target = Filename.concat src "console.bc" in
          let console_bc = Filename.concat (Filename.dirname exe) "console.bc" in
          Fennec_dev.Ui.meanwhile ui "building the console";
          let built = Fennec_dev.Command.run [ "dune"; "build"; "--root"; root; target ] in
          if Fennec_dev.Command.succeeded built then Some console_bc
          else begin
            Fennec_dev.Ui.notice ui Warn (Printf.sprintf "--console: could not build %s — the app needs a `console` target (see `fennec console`)" target);
            List.iter (Fennec_dev.Ui.app ui) (String.split_on_char '\n' (String.trim built.err));
            None
          end
        | _ -> None
    in
    (* what dune watches: an explicit --target if given, else the app's own [dev] alias — the
       convention every fennec app declares ((alias (name dev) (deps server.bc webroot)), or just
       server.bc for a UI-less service). The alias IS "the instance on disk": a web app rebuilds its
       client bundle too, and an API-only app never demands a webroot it doesn't have. *)
    let dev_targets (d : Discover.t) =
      match target with Some t -> [ t ] | None -> [ "@" ^ Filename.concat d.Discover.src_dir "dev" ]
    in
    match Fennec_address.mistake () with
    | Some why when not dry ->
      (* no edit mends the environment, so this is told before anything is built *)
      Printf.eprintf "fennec dev: %s\n" why;
      1
    | _ ->
    if dry then (
      match Discover.find () with
      | Ok d ->
        Printf.printf "server:  %s\nroot:    %s\ntargets: %s\nexe:     %s\n" d.Discover.name d.Discover.root
          (String.concat " " (dev_targets d))
          d.Discover.exe;
        0
      | Error msg ->
        Printf.eprintf "fennec dev: %s\n" msg;
        1)
    else begin
      (* GUARANTEE a clean slate before this dev session — so no leftover from a previous run
         (even a SIGKILL'd one) can hold the dev port. Two layered defences, run BEFORE
         discovery's `dune describe`:
           1. `dune shutdown` — stop any orphaned `dune build --watch` for this workspace (its
              own RPC), so the new build isn't forwarded to a wedged daemon serving stale files;
           2. reap the recorded previous child tree from the pidfile (by pid AND identity, so a
              recycled pid is never killed) — this frees the port directly, and the previous
              supervisor's server also self-exits the moment it sees it's been reparented.
         We deliberately do NOT scan the process table by name (e.g. `pgrep -f 'fennec dev'`):
         a command-line substring match would SIGKILL unrelated processes like
         `vim fennec dev notes.txt`, and the pidfile already covers the legitimate case. *)
      let ui = Fennec_dev.Ui.create () in
      Fennec_dev.Ui.start ui;
      Fennec_dev.Ending.on_signals ();
      Fennec_dev.Ending.add (fun () -> Fennec_dev.Ui.stopped ui);
      Fennec_dev.Ending.add Fennec_dev.Command.stop_all;
      Fennec_dev.Ui.meanwhile ui "reading the project";
      ignore (Fennec_dev.Command.run [ "dune"; "shutdown" ]);
      Fennec_dev.Pidfile.reap_stale ~cwd:(Sys.getcwd ());
      (* opt-in nuclear heal: a full `dune clean` (after the daemon is stopped) for the rare case
         where _build is corrupt in a way a normal restart can't fix. The next build is from
         scratch — fast for an opam-installed fennec (only your app rebuilds), slow with vendored
         deps. Announced because it can pause a while. *)
      if clean then begin
        Fennec_dev.Ui.notice ui Info "dune clean: a full rebuild";
        let cleaned = Fennec_dev.Command.run [ "dune"; "clean" ] in
        if not (Fennec_dev.Command.succeeded cleaned) then Fennec_dev.Ui.notice ui Warn ("dune could not clean — " ^ String.trim cleaned.err)
      end;
      ignore mongo;
      let agent = agent || attach in
      (* Auto-install the persistent, project-agnostic fastlane hook for EVERY known harness whenever
         the agent journal is on (--agent or --attach). The entry is universal + silent-when-idle, so
         an already-running session picks it up transparently (Claude live; Vibe/Codex from their next
         start) and a stopped or killed dev server just leaves it inert — no detach step needed.
         `fennec agent detach` removes it. (--attach stays as an explicit synonym.) *)
      let install_hooks () =
        if agent then (
          (* the dev server is a separate process (no harness env to detect), so install into ALL
             harnesses PRESENT on this machine — never the absent ones, so we don't litter configs *)
          let results = Fennec_fastlane.Attach.install ~harnesses:(Fennec_fastlane.Registry.installed ()) () in
          List.iter (Fennec_dev.Ui.app ui) (String.split_on_char '\n' (Fennec_fastlane.Attach.report results)))
      in
      match exe with
      | Some exe_path ->
        let root = project_root (Sys.getcwd ()) in
        let agent_dir =
          match agent_dir with
          | Some d -> Some d
          | None -> if agent then Some (Fennec_fastlane.Journal.default_dir ~root) else None
        in
        install_hooks ();
        (* explicit-exe override (multi-server repos): we don't run discovery, so we don't know the
           server's precise build targets. With no --target we watch [@@default] — broader than the
           discovered path's scoped [server.bc + webroot], so each edit rebuilds more than strictly
           needed, but it's CORRECT: @@default includes the web root, so client livereload still
           works. Pass --target to scope it. *)
        let console_bc = console_bc_for ~ui ~root ~exe:exe_path in
        Fennec_dev.Supervisor.run ~ui ?port ?agent_dir ?console_bc ~targets:(match target with Some t -> [ t ] | None -> [ "@@default" ]) ~exe:exe_path ~assets ()
      | None -> (
        match Discover.find () with
        | Error msg ->
          Fennec_dev.Ui.working ui None;
          Printf.eprintf "fennec dev: %s\n" msg;
          1
        | Ok d ->
          (* Supervisor expects to run from the workspace root; discovery already scoped to the cwd *)
          Sys.chdir d.Discover.root;
          let agent_dir =
            match agent_dir with Some d -> Some d | None -> if agent then Some (Fennec_fastlane.Journal.default_dir ~root:d.Discover.root) else None
          in
          install_hooks ();
          let console_bc = console_bc_for ~ui ~root:d.Discover.root ~exe:d.Discover.exe in
          Fennec_dev.Supervisor.run ~ui ?port ?agent_dir ?console_bc ~targets:(dev_targets d) ~exe:d.Discover.exe ~assets ())
    end
  in
  let doc = "Run the dev server with livereload" in
  let man =
    [ `S Manpage.s_description;
      `P
        "Start a development loop: run $(b,dune build --watch) (dune is the sole source watcher \
         and builder — including assets, which are dune rules that call $(b,fennec build)) and \
         supervise the server executable. The CLI watches the build OUTPUT with a native \
         filesystem-event watcher: a backend change rebuilds the exe and the server is \
         restarted; a client-only edit live-reloads without a restart, the CLI signalling the \
         server's dev control socket to hot-swap CSS or reload.";
      `P
        "With no $(i,SERVER_EXE), the server is found by asking dune (via $(b,dune describe)) for \
         the one executable whose source calls $(b,Fennec.serve) — so $(b,fennec dev) just works \
         from a project (or app sub-)directory, with nothing to configure. Zero or more than one \
         such executable is a clean error.";
      `P
        "This command is pure convenience. The project is a plain dune project: $(b,dune build \
         --watch) plus $(b,dune exec) still builds and runs it — you lose only the automated \
         restart and CSS hot-swap.";
      `S Manpage.s_examples;
      `Pre "  fennec dev                 # discover the server and run it";
      `Pre "  fennec dev --agent         # same, plus the agent journal + the hook in every harness here";
      `Pre "  fennec dev --agent-dir DIR # the journal only, no harness config touched";
      `Pre "  fennec dev --console       # same, plus a REPL pinned to the bottom of the feed";
      `Pre "  fennec dev --dry-run       # show what would run";
      `Pre "  fennec dev --port 9000     # run an isolated instance on a different port block";
      `Pre "  fennec dev --target @examples/site/dev _build/default/examples/site/server.bc" ]
    @ discovery_man
  in
  Cmd.v (Cmd.info "dev" ~doc ~man)
    Term.(const go $ target_arg $ exe_arg $ assets_arg $ dry_arg $ clean_arg $ port_arg $ mongo_arg $ agent_arg $ attach_arg $ agent_dir_arg $ debug_arg $ console_arg)

let agent_cmd =
  let dir_arg =
    let doc = "Agent state directory. Default uses FENNEC_AGENT_DIR, then XDG state, scoped by project root." in
    Arg.(value & opt (some string) None & info [ "dir" ] ~docv:"DIR" ~doc)
  in
  let timeout_arg =
    let doc = "Maximum seconds to wait for the next dev event." in
    Arg.(value & opt float 12.0 & info [ "timeout" ] ~docv:"SECONDS" ~doc)
  in
  let after_arg =
    let doc = "Wait only for an event whose id is greater than $(docv)." in
    Arg.(value & opt (some int) None & info [ "after" ] ~docv:"ID" ~doc)
  in
  let state_dir dir =
    match dir with
    | Some d -> d
    | None -> Fennec_fastlane.Journal.default_dir ~root:(project_root (Sys.getcwd ()))
  in
  let status =
    let go dir =
      print_string (Fennec_fastlane.Journal.status ~dir:(state_dir dir));
      0
    in
    Cmd.v (Cmd.info "status" ~doc:"Print the current agent attachment state") Term.(const go $ dir_arg)
  in
  let attach =
    let harness_ids_arg =
      let doc = "Attach a specific harness ($(b,claude) | $(b,codex) | $(b,vibe) | $(b,gemini) | $(b,cline) | $(b,cursor)); repeatable. Default: the harnesses present on this machine." in
      Arg.(value & opt_all string [] & info [ "harness" ] ~docv:"ID" ~doc)
    in
    let go harness_ids =
      let harnesses = match harness_ids with [] -> None | ids -> Some (List.filter_map Fennec_fastlane.Registry.find ids) in
      print_endline (Fennec_fastlane.Attach.report (Fennec_fastlane.Attach.install ?harnesses ()));
      0
    in
    Cmd.v
      (Cmd.info "attach" ~doc:"Install the fennec fastlane hook into a coding harness (without starting dev — the inverse of `agent detach`)")
      Term.(const go $ harness_ids_arg)
  in
  let wait =
    let go dir timeout after =
      match Fennec_fastlane.Journal.wait_next ?after ~dir:(state_dir dir) ~timeout () with
      | Ok (_id, s) -> print_endline s; 0
      | Error msg -> prerr_endline msg; 1
    in
    Cmd.v (Cmd.info "wait" ~doc:"Low-level: wait for the next fennec dev agent event") Term.(const go $ dir_arg $ timeout_arg $ after_arg)
  in
  let mark =
    let quiet_arg =
      Arg.(value & flag & info [ "quiet" ] ~doc:"Snapshot silently — for the pre-tool hook; do not print the id.")
    in
    let go dir quiet =
      (* a harness tells its hook which edit it is about, and closes its end; a terminal never does *)
      let input = if quiet then try In_channel.input_all stdin with _ -> "" else "" in
      (* SAME resolution as the hook, so the pre-edit mark and the post-edit hook share one journal *)
      let id = Fennec_fastlane.Journal.mark ~dir:(Fennec_fastlane.Journal.resolve_dir ?override:dir ~input ()) ~input in
      (* --quiet is the pre-tool hook path: emit a valid no-op JSON object ({}) that every harness's
         pre-hook accepts, rather than nothing. Non-quiet (manual) prints the snapshotted id. *)
      if quiet then print_string "{}" else Printf.printf "%d\n" id;
      0
    in
    Cmd.v
      (Cmd.info "mark" ~doc:"Pre-tool hook (and low-level): snapshot the latest event id so the post-tool hook reports exactly this edit's verdict")
      Term.(const go $ dir_arg $ quiet_arg)
  in
  let harness_arg =
    let doc = "Which coding harness called this hook ($(b,claude) | $(b,codex) | $(b,vibe) | $(b,gemini) | $(b,cline) | $(b,cursor)). Selects the injected-feedback JSON shape; baked into each installed hook. Default: claude." in
    Arg.(value & opt string "claude" & info [ "harness" ] ~docv:"ID" ~doc)
  in
  let hook =
    let go dir timeout harness_id =
      let input = try In_channel.input_all stdin with _ -> "" in
      let harness = Option.value (Fennec_fastlane.Registry.find harness_id) ~default:Fennec_fastlane.Claude.adapter in
      (* resolve the journal from the PAYLOAD (edited file's project), so this one global hook talks to
         the right project among many — not whatever cwd the harness happened to spawn us in *)
      let agent_dir = Fennec_fastlane.Journal.resolve_dir ?override:dir ~input () in
      (match Fennec_fastlane.Hook.run ~harness ~dir:agent_dir ~timeout ~input with "" -> () | out -> print_endline out);
      0
    in
    Cmd.v
      (Cmd.info "hook" ~doc:"Post-tool hook: block for the next dev verdict and emit it as the calling harness's injected feedback")
      Term.(const go $ dir_arg $ timeout_arg $ harness_arg)
  in
  let stop =
    let go dir harness_id =
      let input = try In_channel.input_all stdin with _ -> "" in
      let harness = Option.value (Fennec_fastlane.Registry.find harness_id) ~default:Fennec_fastlane.Claude.adapter in
      (match harness.Fennec_fastlane.Harness.render_stop, Fennec_fastlane.Journal.stop_reason ~dir:(Fennec_fastlane.Journal.resolve_dir ?override:dir ~input ()) ~input with
       | Some render, Some reason -> print_endline (render reason)
       | _ -> ());
      0
    in
    Cmd.v
      (Cmd.info "stop" ~doc:"Turn-end (Stop) hook: keep the session going, once per verdict, while its own edits left build or test problems; silent otherwise")
      Term.(const go $ dir_arg $ harness_arg)
  in
  let detach =
    let go () =
      let results = Fennec_fastlane.Attach.uninstall () in
      print_endline (Fennec_fastlane.Attach.detach_report results);
      0
    in
    Cmd.v (Cmd.info "detach" ~doc:"Remove the fennec fastlane hook from every coding harness (the inverse of `dev --agent`)") Term.(const go $ const ())
  in
  let selftest =
    let go () =
      let results = Fennec_fastlane.Selftest.run () in
      List.iter (fun (id, ok) -> Printf.printf "  %s  %s\n%!" (if ok then "ok " else "FAIL") id) results;
      if List.for_all snd results then (print_endline "all harness adapters ok"; 0) else 1
    in
    Cmd.v (Cmd.info "selftest" ~doc:"Exercise the emit→hook loop for every coding-harness adapter (offline)") Term.(const go $ const ())
  in
  let errors =
    let go dir after =
      print_string (Fennec_fastlane.Journal.errors_report ~dir:(state_dir dir) ?after ());
      0
    in
    Cmd.v
      (Cmd.info "errors" ~doc:"List runtime HTTP errors (5xx / error-funnel) seen by fennec dev this session")
      Term.(const go $ dir_arg $ after_arg)
  in
  let doc = "Agent-facing hook helpers for fennec dev --agent" in
  Cmd.group (Cmd.info "agent" ~doc) [ status; attach; detach; mark; wait; hook; stop; selftest; errors ]

let new_cmd =
  let name_arg =
    let doc = "Name of the new app (becomes the project directory + package name)." in
    Arg.(required & pos 0 (some string) None & info [] ~docv:"NAME" ~doc)
  in
  let go name = Fennec_dev.New_app.run name in
  let doc = "Scaffold a full, working, isomorphic web app" in
  let man =
    [ `S Manpage.s_description;
      `P
        "Create a new directory $(i,NAME) containing a full, WORKING, isomorphic Fennec web app: its \
         own $(b,dune-project) (with the $(b,.mlx) dialect stanza + the $(b,fennec)/$(b,fennec-cli) \
         deps — no external $(b,mlx), the parser is vendored), and the complete default layout — \
         file-routed SSR pages ($(b,web/apps/main)), a shared components library with one hydrated \
         island (the Counter), a document shell, always-on $(b,web/methods)/$(b,web/handlers) folders, \
         $(b,collections/) for the data and $(b,workflows/) for the business logic, \
         and the dual-compile plumbing that mirrors $(b,web/) for the browser bundle, folded into the \
         root $(b,dune) as a phantom $(b,_client) block (no $(b,_client/) source files — outputs \
         materialise under $(b,_build)).";
      `P
        "Immediately after, $(b,cd NAME && dune build) compiles server + bundle and $(b,fennec dev) \
         serves real SSR HTML, hydrates the island, and lights up the editor on the $(b,.mlx) — the \
         wiring you'd otherwise assemble by hand, now zero-touch. From there, adding a page, component, \
         method, or handler is DROP-A-FILE; adding a whole second app is $(b,fennec add app).";
      `S Manpage.s_examples;
      `Pre "  fennec new hello-fennec     # scaffold ./hello-fennec";
      `Pre "  cd hello-fennec && dune build && fennec dev" ]
    @ discovery_man
  in
  Cmd.v (Cmd.info "new" ~doc ~man) Term.(const go $ name_arg)

let add_cmd =
  let app_cmd =
    let name_arg =
      let doc = "Name of the app to add (becomes web/apps/NAME/ + the NAME_app library)." in
      Arg.(required & pos 0 (some string) None & info [] ~docv:"NAME" ~doc)
    in
    let go name = Fennec_dev.Add_app.run name in
    let doc = "Add a second (or third…) page-app to the current project" in
    let man =
      [ `S Manpage.s_description;
        `P
          "Add a page-app $(i,NAME) to the Fennec project in the current directory. A page-app is the \
           one structural thing that is NOT just drop-a-file: it compiles a SECOND time for the browser \
           (its own hydrated bundle), and that per-app client mirror needs its own $(b,dune) library — \
           which dune cannot generate at build time (it forbids $(b,\\(subdir …\\)) inside a \
           $(b,dynamic_include)). So a real mirror $(b,dune) file is required, and this command writes \
           it for you.";
        `P
          "It is deliberately CREATE-ONLY: it writes new files and NEVER edits your $(b,dune) or \
           $(b,server.ml), so it can't corrupt the project. It creates $(b,web/apps/NAME/) (a minimal \
           working app — file-routed pages, a layout shell, a stylesheet), $(b,web/documents/NAME_shell.mlx) \
           (its own document shell, pointing at THIS app's bundle so a second app never loads the first \
           app's JS/CSS), and $(b,_client/apps/NAME_client/dune) (the browser-bundle mirror). Everything \
           else — bundle staging, the served path, the webroot merge — is already glob-driven in the root \
           dune, so those three files are the whole footprint. It then PRINTS the two edits that mount it \
           (see MOUNTING).";
        `P
          "Safe to re-run: a name collision is refused, nothing is clobbered. After it, $(b,dune build) \
           compiles the new app; mount it and $(b,fennec dev) serves it. $(b,fennec doctor) flags an app \
           that exists but isn't mounted yet.";
        `S "MOUNTING";
        `P
          "Two edits, because $(b,fennec) never rewrites your files. First LINK the library: add \
           $(b,NAME_app) to BOTH the server and console $(b,\\(libraries …\\)) in the project's dune. \
           Then ROUTE it, one of:";
        `P "· a subpath on an existing host (the default the app is built for) — add its mount:";
        `Pre "      ~mounts:[ Main_app.Routes.mount; Admin_app.Routes.mount ]";
        `P "· or its own subdomain — a new endpoint (also set $(b,let base = \"\") in main.mlx):";
        `Pre
          "      let admin =\n\
          \        Paw.endpoint ~name:\"admin\" ~hosts:[ \"admin.example.com\" ] ()\n\
          \        |> Paw.pipe common\n\
          \        |> Paw.app (Fur_ssr.handler ~styles:App_styles.css ~mounts:[ Admin_app.Routes.mount ])\n\
          \      let () = Fennec.serve [ main; admin ]";
        `S Manpage.s_examples;
        `Pre "  fennec add app admin           # add the app + its shell + its mirror, print the mount";
        `Pre "  dune build                     # compiles it; then do the two edits above" ]
      @ discovery_man
    in
    Cmd.v (Cmd.info "app" ~doc ~man) Term.(const go $ name_arg)
  in
  let doc = "Add structure to the current project (an app)" in
  let man =
    [ `S Manpage.s_description;
      `P
        "Add to an EXISTING Fennec project (contrast $(b,fennec new), which creates one from scratch). \
         It only ever creates files — never rewrites your source — so the project stays dune-driven: \
         $(b,dune build) and $(b,dune runtest) work on the result with no $(b,fennec) in the loop.";
      `S Manpage.s_commands ]
    @ discovery_man
  in
  Cmd.group (Cmd.info "add" ~doc ~man) [ app_cmd ]

let doctor_cmd =
  let go () = Fennec_dev.Doctor.run () in
  let doc = "Check the .mlx toolchain (the thing to run when a web app won't build)" in
  let man =
    [ `S Manpage.s_description;
      `P
        "Verify that the whole $(b,.mlx) dialect toolchain reached your machine — now self-contained \
         in $(b,fennec-cli) (the mlx parser is vendored): the $(b,fennec) binary itself (the build \
         preprocessor is $(b,fennec mlx-pp)), $(b,ocamlmerlin-fennec-mlx) (the editor reader), \
         $(b,node) (only needed if a bundle imports npm packages), the OPTIONAL $(b,ocamlmerlin-mlx) \
         (an editor error-recovery upgrade — the reader works without it), AND that this project's \
         $(b,dune-project) declares the $(b,\\(dialect \\(name mlx\\) …\\)) stanza. For each missing \
         piece it prints the exact remedy to run or paste; when everything required is present it \
         prints a green $(b,toolchain OK).";
      `P
        "This is the first thing to run when a Fennec web app fails to build with a cryptic \
         preprocessor error, or when $(b,.mlx) IntelliSense is dead in the editor. Exit status is \
         non-zero when something required is missing, so it doubles as a CI / setup gate.";
      `P
        "In a web project it also runs an ADVISORY app-topology check: it flags an app you created \
         (see $(b,fennec add app)) but never mounted in $(b,server.ml), and an app hand-made without \
         its client-bundle mirror. Advisory only — it never changes the exit code, since $(b,dune \
         build) is the authoritative error.";
      `S Manpage.s_examples;
      `Pre "  fennec doctor                  # check the toolchain + app topology in the current project" ]
    @ discovery_man
  in
  Cmd.v (Cmd.info "doctor" ~doc ~man) Term.(const go $ const ())

let skill_cmd =
  let go () =
    print_string (Fennec_dev.Skill_doc.render ());
    0
  in
  let doc = "Print generated Fennec guide content for humans and coding agents" in
  let man =
    [ `S Manpage.s_description;
      `P
        "Print a terse Markdown guide that doubles as SKILL.md-style content for coding agents. \
         It is generated by the installed $(b,fennec) binary; no harness files are installed or \
         written." ]
  in
  Cmd.v (Cmd.info "skill" ~doc ~man) Term.(const go $ const ())

let discover_cmd =
  let json_arg =
    let doc = "Emit schema-versioned JSON instead of the bounded terminal card." in
    Arg.(value & flag & info [ "json" ] ~doc)
  in
  let more_arg =
    let doc = "Expand the card with more public items and evidence while keeping output bounded." in
    Arg.(value & flag & info [ "more" ] ~doc)
  in
  let why_arg =
    let doc = "Explain a discover id, accepting exact ids or unique prefixes." in
    Arg.(value & opt (some string) None & info [ "why" ] ~docv:"ID" ~doc)
  in
  let browse_arg =
    let doc = "Browse one shallow public module surface, e.g. Paw or Fennec.Accounts." in
    Arg.(value & opt (some string) None & info [ "browse" ] ~docv:"MODULE" ~doc)
  in
  let query_arg =
    let doc = "Task-shaped question, e.g. \"build login with signed cookies\"." in
    Arg.(value & pos_all string [] & info [] ~docv:"TASK" ~doc)
  in
  let go json more why browse query_words =
    let query = match query_words with [] -> None | xs -> Some (String.concat " " xs) in
    let opts : Fennec_discover_core.Discover_model.options = { json; more; query; why; browse } in
    print_string (Fennec_discover.Discover.run opts);
    0
  in
  let doc = "Discover the Fennec way to solve a task" in
  let man =
    [ `S Manpage.s_description;
      `P
        "Answer task-shaped orientation questions from the source-generated Fennec framework \
         snapshot. This is not symbol lookup: it is for the pre-edit phase where a human or \
         coding agent needs the public API path, source-backed evidence, and safe next drills.";
      `S Manpage.s_examples;
      `Pre "  fennec discover \"build login with signed cookies\"";
      `Pre "  fennec discover \"SSR page with client-side counter\"";
      `Pre "  fennec discover --browse Paw";
      `Pre "  fennec discover --why api:Paw.Basic_auth.make";
      `Pre "  fennec discover --json \"write an HTTP test\"" ]
  in
  Cmd.v (Cmd.info "discover" ~doc ~man) Term.(const go $ json_arg $ more_arg $ why_arg $ browse_arg $ query_arg)

(* `fennec console` — an interactive REPL with the whole app + framework loaded, no HTTP server. It
   builds and runs the project's `console` target (a bytecode toplevel whose main is
   [Fennec.console_run]), which boots the same runtime as the server (the persistent burrow in dev) and
   serves an eval socket; this process is the terminal driver that connects to it. If a console is
   already running for this project, we attach to that one instead of spawning a second. *)
let console_cmd =
  let module App = Fennec_dev.Console_app in
  let eval_arg =
    let doc =
      "Evaluate $(docv) (one OCaml toplevel phrase) against the app and exit — no REPL: print what it \
       returns, exit non-zero on a type error or an exception. For scripts, deploy steps and system tests."
    in
    Arg.(value & opt (some string) None & info [ "e"; "eval" ] ~docv:"PHRASE" ~doc)
  in
  let port_arg =
    let doc =
      "The port of the $(b,fennec dev) whose data to share (its database is per port, under \
       .fennec/db/PORT). Default 4000, fennec dev's own default."
    in
    Arg.(value & opt int 4000 & info [ "p"; "port" ] ~docv:"PORT" ~doc)
  in
  let keep_arg =
    let doc =
      "Boot the console and keep it, with no REPL, until interrupted. Each $(b,--eval) on the same data then \
       attaches to it, where on its own it boots the whole app first; with the $(b,FENNEC_CONSOLE_SOCK) this \
       prints in its environment, it takes milliseconds."
    in
    Arg.(value & flag & info [ "keep" ] ~doc)
  in
  let line s = if s = "" || s.[String.length s - 1] = '\n' then s else s ^ "\n" in
  (* the session: the REPL, or one phrase *)
  let session eval sock =
    match eval with
    | None -> Fennec_console.Repl.run ~sock_path:sock; 0
    | Some phrase -> (
      match Fennec_console.Repl.eval_once ~sock_path:sock phrase with
      | Ok out -> print_string (line out); flush stdout; 0
      | Error out -> prerr_string (line out); flush stderr; 1)
  in
  let kept sock = Printf.printf "%s=%s\nfennec console: ready\n%!" Paw.Dev_proto.env_console_sock sock in
  let go eval keep port =
    match Sys.getenv_opt Paw.Dev_proto.env_console_sock with
    | Some sock when eval <> None && App.answers sock -> session eval sock
    | _ ->
    match Fennec_dev.Ui.during "reading the project" Fennec_dev.Discover.find with
    | Error e -> Printf.eprintf "fennec console: %s\n%!" e; 1
    | Ok d ->
      (* the dev server's data and secret (both keyed off the directory `fennec dev` runs in), so the
         console sees — and its sessions/tokens agree with — what the server serves; an explicit
         MONGO_URL (a test's sandbox) wins *)
      Fennec_dev.Dev_db.ensure_console ~root:(Sys.getcwd ()) ~base_port:port;
      let sock = Fennec_console.Paths.socket ~root:d.Fennec_dev.Discover.root ~db:(Option.value (Sys.getenv_opt "MONGO_URL") ~default:"") in
      if App.answers sock then (if keep then (kept sock; 0) else session eval sock) (* attach to the running one on this data *)
      else begin
        let console_target = Filename.concat d.Fennec_dev.Discover.src_dir "console.bc" in
        let console_bc = Filename.concat (Filename.dirname d.Fennec_dev.Discover.exe) "console.bc" in
        (* build from the workspace root so the root-relative target resolves regardless of the cwd *)
        let built =
          Fennec_dev.(Ui.during "building the console" (fun () -> Command.run [ "dune"; "build"; "--root"; d.Discover.root; console_target ]))
        in
        if not (Fennec_dev.Command.succeeded built) then begin
          prerr_string (line built.err);
          Printf.eprintf
            "fennec console: could not build %s — the app needs a `console` target (a scaffold has one):\n\
            \  (rule (target console.ml) (action (with-stdout-to console.ml (echo \"let () = Fennec.console_run ()\\n\"))))\n\
            \  (executable (name console) (modes byte) (modules console) (link_flags (-linkall))\n\
            \   (libraries <your server's libraries> fennec.console.engine))\n%!"
            console_target;
          1
        end
        else begin
          Fennec_dev.Stublibs.ensure (); (* CAML_LD_LIBRARY_PATH so the bytecode console finds its C stubs *)
          Fennec_dev.Dev_secret.ensure ~root:(Sys.getcwd ()) ();
          Fennec_dev.Ending.on_signals ();
          match Fennec_dev.Ui.during "starting the app" (fun () -> App.start ~program:console_bc ~socket:sock) with
          | Error said -> Printf.eprintf "fennec console: the app did not start\n%s%!" (line said); 1
          | Ok app -> Fun.protect ~finally:(fun () -> App.stop app) (fun () -> if keep then (kept sock; App.wait app; 1) else session eval sock)
        end
      end
  in
  let doc = "Open a REPL with the app + framework loaded (no HTTP server) — or run one expression against it with --eval" in
  let man =
    [ `S Manpage.s_description;
      `P
        "Boot the whole app — the framework, your libraries, the data backend (the persistent burrow in \
         dev) — into an OCaml toplevel and drop into a REPL, like $(b,iex -S mix) or $(b,rails console). \
         It runs the project's $(b,console) target (which calls $(b,Fennec.console_run), not \
         $(b,Fennec.serve), so it never disturbs the real server) and connects this terminal to it.";
      `P
        "Evaluate against the live runtime: query collections, call handlers, exercise Accounts, try a \
         Sift query. The backend is shared on disk, so what you see and change is the same data the dev \
         server serves. If a console is already running for this project, $(b,fennec console) attaches \
         to it. Ctrl-C cancels a running evaluation; Ctrl-D leaves.";
      `P
        "$(b,--eval) runs one phrase the same way and exits — $(b,rails runner) / $(b,mix run -e): \
         backfill a field, fire a job by hand, poke the app from a deploy script or a test.";
      `S Manpage.s_examples;
      `Pre "  fennec console";
      `Pre "  Pulse.find Task.collection (Sift.Filter.empty)";
      `Pre "  fennec console --eval 'Task.count []'";
      `Pre "  fennec console --keep        # then many --eval, elsewhere, that do not boot the app";
      `Pre "  fennec console --port 9183   # beside a `fennec dev --port 9183`" ]
  in
  Cmd.v (Cmd.info "console" ~doc ~man) Term.(const go $ eval_arg $ keep_arg $ port_arg)

(* Internal: the persistent esbuild worker `fennec dev` spawns. Not for direct use. *)
let worker_cmd =
  let socket_arg = Arg.(required & pos 0 (some string) None & info [] ~docv:"SOCKET") in
  let go socket = Esbuild_worker.serve ~socket (* loops until signalled; never returns *) in
  let doc = "(internal) persistent esbuild build worker used by fennec dev" in
  Cmd.v (Cmd.info "__esbuild-worker" ~doc ~docs:"INTERNAL COMMANDS") Term.(const go $ socket_arg)

(* Internal: the `.mlx` dialect preprocessor. The dialect stanza in dune-project runs
   `%{bin:fennec} mlx-pp %{input-file}` on every `.mlx`; we parse it in-process with the VENDORED
   mlx parser (no external `mlx` package, no separate binary) and write mlx-pp's exact binary-AST
   format to stdout. This is the CLI's third role — a real build dependency for any `.mlx` project,
   not convenience — folded into the one `fennec` binary. Not run by hand. *)
let mlx_pp_cmd =
  let input_arg =
    Arg.(required & pos 0 (some string) None & info [] ~docv:"INPUT-FILE"
           ~doc:"The .mlx file to preprocess to a binary AST on stdout.")
  in
  let go input = Fennec_mlx_cli.main [| "mlx-pp"; input |] in
  let doc = "(internal) the .mlx dialect build preprocessor (run by dune)" in
  let man =
    [ `S Manpage.s_description;
      `P
        "Preprocess a $(b,.mlx) file to a binary OCaml AST on stdout — the build step dune's \
         $(b,\\(dialect \\(name mlx\\) …\\)) stanza invokes as $(b,%{bin:fennec} mlx-pp \
         %{input-file}). It runs the fennec pre-pass (bare JSX text + $(b,{expr}) interpolation) \
         then parses with the vendored mlx parser entirely in-process: no external $(b,mlx) opam \
         package and no separate preprocessor binary. Not for direct use." ]
  in
  Cmd.v (Cmd.info "mlx-pp" ~doc ~man ~docs:"INTERNAL COMMANDS") Term.(const go $ input_arg)

(* The .mlx build-codegen tools, exposed as subcommands — the ONE way every Fennec project (the in-repo
   examples AND a standalone `fennec new` app) reaches the codegen, via %{bin:fennec} in a dune rule. Each
   mode calls a typed entry in the shared fennec_fur_tools lib directly; cmdliner owns the parsing (no argv
   dispatch, no `--` escape), so a rule reads `%{bin:fennec} route-gen glue . .`. Listed under INTERNAL
   COMMANDS: machine-facing, never run by hand. A clean return is 0. *)
let route_gen_cmd =
  let module RG = Fennec_fur_tools.Route_gen_lib in
  let pos n docv = Arg.(required & pos n (some string) None & info [] ~docv) in
  let glue =
    let go app_dir out_dir = RG.emit_glue app_dir out_dir; 0 in
    Cmd.v (Cmd.info "glue" ~doc:"Emit routes.ml + paths.ml + the client router mount for one app dir.")
      Term.(const go $ pos 0 "APP_DIR" $ pos 1 "OUT_DIR")
  in
  let routes =
    let go apps_dir out_dir = RG.emit_routes apps_dir out_dir; 0 in
    Cmd.v (Cmd.info "routes" ~doc:"Emit routes.ml + paths.ml for a file-routed app dir.")
      Term.(const go $ pos 0 "APPS_DIR" $ pos 1 "OUT_DIR")
  in
  let mirror =
    let go src_dir out_dir rel_src = RG.emit_mirror src_dir out_dir rel_src; 0 in
    Cmd.v (Cmd.info "mirror" ~doc:"Emit the client-mirror dune.inc for a source tree.")
      Term.(const go $ pos 0 "SRC_DIR" $ pos 1 "OUT_DIR" $ pos 2 "REL_SRC")
  in
  let app_bundles =
    let go apps_dir out_dir rel_src components_lib = RG.emit_app_bundles ?components_lib apps_dir out_dir rel_src; 0 in
    let components_lib =
      Arg.(value & opt (some string) None & info [ "components-lib" ] ~docv:"LIB"
             ~doc:"The components' client-mirror library the islands bundle links (default app_components_client).")
    in
    Cmd.v (Cmd.info "app-bundles" ~doc:"Emit the per-app jsoo bundle stanzas (+ the islands bundle) dune.inc.")
      Term.(const go $ pos 0 "APPS_DIR" $ pos 1 "OUT_DIR" $ pos 2 "REL_SRC" $ components_lib)
  in
  let handler_bundles =
    let go dir out_dir client_lib = RG.emit_handler_bundles dir out_dir client_lib; 0 in
    Cmd.v (Cmd.info "handler-bundles" ~doc:"Emit the per-handler jsoo bundle stanzas dune.inc.")
      Term.(const go $ pos 0 "DIR" $ pos 1 "OUT_DIR" $ pos 2 "CLIENT_LIB")
  in
  let doc = "(internal) file-tree route + client-mirror + bundle codegen (run by dune)" in
  Cmd.group (Cmd.info "route-gen" ~doc ~docs:"INTERNAL COMMANDS")
    [ glue; routes; mirror; app_bundles; handler_bundles ]

let style_extract_cmd =
  let out = Arg.(required & pos 0 (some string) None & info [] ~docv:"OUT.ML"
                   ~doc:"Output OCaml module (the concatenated scoped CSS + the inline table).") in
  let tokens = Arg.(value & opt (some string) None & info [ "tokens" ] ~docv:"SHEET"
                      ~doc:"The app :root token sheet; $(b,var(--brand)) is resolved against it at build time.") in
  let dirs = Arg.(value & pos_right 0 string [] & info [] ~docv:"DIR"
                    ~doc:"Component source directories to scan for $(b,[%%style]).") in
  let go out tokens_sheet dirs =
    let wrong = ref 0 in
    let check ~file sheet =
      match Fennec_buildkit.Css.transform sheet with
      | (_ : string) -> ()
      | exception Failure what -> incr wrong; prerr_endline (Fennec_dev.Mistake.explain ~file what)
    in
    Fennec_fur_tools.Style_extract_lib.run ~check ~out ~tokens_sheet ~dirs;
    min 1 !wrong
  in
  let doc = "(internal) extract + scope component [%%style] into one module (run by dune)" in
  Cmd.v (Cmd.info "style-extract" ~doc ~docs:"INTERNAL COMMANDS") Term.(const go $ out $ tokens $ dirs)

(* Run + verify the app across five cuts. The default (no SUITE) is the fast unit gate;
   $(b,http) and $(b,browser) each boot a dedicated, isolated app instance per suite (its own
   port — and, later, its own database) so stateful suites run in parallel deterministically;
   $(b,system) drives the real $(b,fennec dev) lifecycle (replacing the old e2e/*.sh scripts);
   $(b,docs) checks doc-coverage (warn by default). $(b,new <cut> <name>) scaffolds a suite. *)
let test_cmd =
  let module R = Fennec_testcmd.Run in
  let pos_arg =
    Arg.(value & pos_all string [] & info [] ~docv:"SUITE"
           ~doc:"Which cut: unit (default), http, browser, system, docs, all — $(b,docs PATH...) checks doc-coverage; $(b,new <cut> <name>) scaffolds a suite.")
  in
  let grep_arg = Arg.(value & opt (some string) None & info [ "grep"; "g" ] ~docv:"RE" ~doc:"Run only tests whose name (the $(b,let%http)/$(b,let%browser)/$(b,let%system) label) contains $(docv). A filter that matches nothing fails — never a silent pass.") in
  let max_failures_arg = Arg.(value & opt (some int) None & info [ "max-failures"; "x" ] ~docv:"N" ~doc:"Stop after $(docv) suites fail.") in
  let no_fail_fast_arg = Arg.(value & flag & info [ "no-fail-fast" ] ~doc:"Run every suite even after a failure (default stops at the first).") in
  let jobs_arg = Arg.(value & opt (some int) None & info [ "jobs"; "j" ] ~docv:"N" ~doc:"Parallel suites (default: CPUs; $(b,-j1) forces serial).") in
  let manual_arg = Arg.(value & flag & info [ "manual" ] ~doc:"System cut: also run the $(b,let%system_manual) scenarios.") in
  let headed_arg = Arg.(value & flag & info [ "headed" ] ~doc:"Browser cut: show the browser window.") in
  let screenshots_arg = Arg.(value & opt (some string) None & info [ "screenshots" ] ~docv:"DIR" ~doc:"Browser cut: write a PNG on failure into $(docv).") in
  let port_arg = Arg.(value & opt int R.default_options.base_port & info [ "port" ] ~docv:"BASE" ~doc:"Base port for per-suite instance blocks.") in
  let strict_arg = Arg.(value & flag & info [ "strict" ] ~doc:"Docs cut: fail (exit non-zero) on any undocumented or $(b,.ml)-only export — a CI gate. Default: warn only.") in
  let private_arg = Arg.(value & flag & info [ "private" ] ~doc:"Docs cut: also check $(b,.ml) top-level definitions, not just $(b,.mli) exports.") in
  let promote_arg = Arg.(value & flag & info [ "promote" ] ~doc:"Docs cut: move each doc that lives only in a $(b,.ml) up into the sibling $(b,.mli), where it renders. Idempotent; the $(b,.mli) wins on conflict.") in
  let discover_arg = Arg.(value & flag & info [ "discover" ] ~doc:"Docs cut: also check the embedded discover snapshot against golden task queries.") in
  let mongo_arg = Arg.(value & flag & info [ "mongo" ] ~doc:"Use real MongoDB for http/browser app tests: launch one isolated managed $(b,mongod) replica set per suite and pass its URL as $(b,MONGO_URL). Without this flag, spawned app instances use explicit $(b,MONGO_URL=:memory:) for fast deterministic tests. If mongod is unavailable, the requested suite fails clearly.") in
  let go positionals grep max_failures no_fail_fast jobs manual headed screenshots base_port strict private_ promote discover mongo =
    let opts ?(paths = []) suite =
      { R.suite; grep; max_failures; fail_fast = not no_fail_fast; jobs; manual; headed;
        screenshots; base_port; mongo; strict; private_; promote; paths }
    in
    let discover_gate code =
      if not discover then code
      else
        match Fennec_discover.Discover.check () with
        | [] ->
          Printf.printf "discover: golden task snapshot ok\n%!";
          code
        | failures ->
          List.iter (Printf.eprintf "discover: %s\n%!") failures;
          1
    in
    match positionals with
    | "new" :: rest -> R.scaffold rest               (* fennec test new <cut> <name> — scaffold a suite *)
    | "docs" :: paths -> discover_gate (R.run (opts ~paths R.Docs))  (* trailing positionals are paths to check *)
    | [] -> R.run (opts R.Unit)
    | suite :: _ ->
      (match R.suite_of_string suite with
       | Error msg -> Printf.eprintf "fennec test: %s\n" msg; 1
       | Ok suite -> R.run (opts suite))
  in
  let doc = "Run + verify the app: tests (unit, http, browser, system) and doc-coverage (docs)" in
  let man =
    [ `S Manpage.s_description;
      `P
        "Run the app's tests in one of five cuts. $(b,fennec test) with no argument runs the \
         fast $(b,unit) gate (delegates to $(b,dune runtest)). $(b,http) and $(b,browser) boot a \
         DEDICATED, isolated app instance per suite — its own port (and, in future, its own \
         database) — so stateful suites run in parallel, deterministically, without sharing \
         state. $(b,system) drives the real $(b,fennec dev) lifecycle end-to-end (process \
         hygiene, port reclaim, host routing, livereload, the error panel) — the typed, \
         deterministic replacement for the old $(b,e2e/*.sh) scripts. $(b,docs) checks \
         doc-coverage — a verification like any other, but WARN by default ($(b,--strict) makes \
         it a CI gate; $(b,--promote) moves $(b,.ml)-only docs into the $(b,.mli)). $(b,all) runs \
         unit, then http, then browser, then system, then docs (fast-to-slow; docs only warns, so \
         $(b,all) stays green on a half-documented tree unless $(b,--strict)).";
      `P
        "Suites live by convention in $(b,test/http/), $(b,test/browser/), and $(b,test/system/). \
         Authoring is zero-ceremony: drop a $(b,*_test.ml) with a $(b,let%http) / $(b,let%browser) / \
         $(b,let%system) block — no main, no env wiring, no dune edit (the cut's library picks new \
         files up). $(b,fennec test new <cut> <name>) scaffolds the first one. For http/browser \
         fennec owns the lifecycle — build, boot a per-suite isolated instance, run, tear down. \
         System suites instead spawn $(b,fennec dev) themselves (the System layer reaps the whole \
         process group on teardown). A system scenario written with $(b,let%system_manual) is built \
         but skipped unless $(b,--manual) (e.g. one that runs $(b,fennec dev --clean), which wipes \
         the shared _build).";
      `S Manpage.s_examples;
      `Pre "  fennec test                    # the fast unit gate";
      `Pre "  fennec test http               # the Http suites, each isolated";
      `Pre "  fennec test browser -j1        # the Browser suites, serially";
      `Pre "  fennec test system             # drive the real fennec dev (was e2e/*.sh)";
      `Pre "  fennec test all                # everything, fast-to-slow";
      `Pre "  fennec test docs               # doc-coverage (warn-only)";
      `Pre "  fennec test docs --strict      # …make missing docs a CI gate";
      `Pre "  fennec test docs --promote     # move .ml-only docs into the .mli";
      `Pre "  fennec test new system reclaim # scaffold test/system/reclaim_test.ml" ]
    @ discovery_man
  in
  Cmd.v (Cmd.info "test" ~doc ~man)
    Term.(const go $ pos_arg $ grep_arg $ max_failures_arg $ no_fail_fast_arg $ jobs_arg $ manual_arg $ headed_arg $ screenshots_arg $ port_arg $ strict_arg $ private_arg $ promote_arg $ discover_arg $ mongo_arg)

(* Generate (to stdout) a module running the executable {@ocaml[ ]} doc examples from the .mli
   interfaces in a directory. Not run by hand — wired by a one-time dune (rule), the route-gen
   pattern, so an example in a public interface both renders in odoc AND runs as a test. *)
let gen_doctests_cmd =
  let dir_arg = Arg.(value & pos 0 string "." & info [] ~docv:"DIR" ~doc:"Directory whose .mli interfaces to scan (default: the current directory).") in
  let go dir = print_string (Fennec_docs.Doctest_gen.generate ~dir); 0 in
  let doc = "(internal) generate .mli doctests for a dune rule" in
  let man =
    [ `S Manpage.s_description;
      `P
        "Emit, to stdout, an OCaml module that runs every executable $(b,{@ocaml[ ... ]}) example \
         in the $(b,.mli) interfaces under $(docv) as a test. Intended for a one-time dune rule \
         (like $(b,route-gen)) so interface examples render in odoc AND execute:";
      `Pre "  (rule (deps (glob_files *.mli))";
      `Pre "        (action (with-stdout-to fennec_doctests.ml (run %{bin:fennec} gen-doctests .))))";
      `P "The generated module joins the library via $(b,\\(modules :standard\\)) and runs under $(b,fennec test)." ]
  in
  Cmd.v (Cmd.info "gen-doctests" ~doc ~man ~docs:"INTERNAL COMMANDS") Term.(const go $ dir_arg)

let clean_cmd =
  let db =
    Arg.(value & flag & info [ "db" ] ~doc:"Also reset the dev database (destructive). Embedded by default; an external mongo's dev DB is dropped via the driver. Never touches test/e2e databases.")
  in
  let force =
    Arg.(value & flag & info [ "force"; "f" ] ~doc:"Skip the confirmation prompt (required for --db in CI / non-interactive shells).")
  in
  let go db force =
    match Fennec_dev.Build_dir.here () with
    | Error why -> Printf.eprintf "fennec clean: %s\n%!" why; 1
    | Ok root -> Fennec_dev.Lifecycle.clean ~root ~db ~force ()
  in
  let doc = "Remove build artifacts; with --db, also reset the dev database" in
  let man =
    [ `S Manpage.s_description;
      `P
        "Remove all that was built, for $(b,fennec dev), $(b,fennec test) and $(b,fennec release) alike. The dev \
         database is left alone — it lives outside $(b,_build) on purpose, so a clean never costs you your dev data. \
         Not while $(b,fennec dev) runs here, which builds into what would be removed.";
      `P
        "With $(b,--db) it ALSO resets the dev database: the embedded $(b,.fennec/db) by default, or — \
         if $(b,MONGO_URL) points at a real mongo — that one database, dropped via the driver. It NEVER \
         touches a test or e2e database (those are $(b,:memory:) / per-scenario with their own \
         $(b,fennec_test_*) names), so it can't trip over a test run. Destructive, so it prompts to \
         confirm (or needs $(b,--force) in CI / non-interactive shells).";
      `S Manpage.s_examples;
      `Pre "  fennec clean                   # drop build artifacts; keep dev data";
      `Pre "  fennec clean --db              # also reset the dev database (prompts to confirm)";
      `Pre "  fennec clean --db --force      # ... without the prompt (CI)" ]
  in
  Cmd.v (Cmd.info "clean" ~doc ~man) Term.(const go $ db $ force)

let main_cmd =
  let doc = "Native asset bundler and the Fennec framework's dev + test CLI" in
  let man =
    [ `S Manpage.s_description;
      `P
        "$(b,fennec) is the command-line companion to a Fennec app's $(b,dune) build. dune owns \
         the build graph and is the sole watcher of your source; $(b,fennec) does the parts dune \
         can't: it bundles assets — JavaScript via esbuild, CSS/SCSS via Lightning CSS + grass, \
         from one self-contained binary (no Node, no separate toolchain) — and it drives the \
         development and verification lifecycle.";
      `P
        "$(b,build) bundles assets (and is what your dune rules call); $(b,dev) runs the \
         supervised livereload loop; $(b,test) runs and verifies everything — unit, http, \
         browser, and system tests, plus doc-coverage ($(b,fennec test docs)).";
      `P
        "Run $(b,fennec) with no arguments for the generated project guide. Use $(b,fennec discover \
         \"task\") before editing to find the source-backed Fennec path, then $(b,fennec dev \
         --agent) when a coding agent should receive devserver feedback after edits.";
      `P
        "$(b,fennec) is convenience and quality on top, never a replacement for dune: delete it \
         and the project is still a plain dune project — $(b,dune build) and $(b,dune exec) build \
         and run it. You lose only the automated restart, CSS hot-swap, and orchestrated test cuts.";
      `S Manpage.s_commands;
      `S "INTERNAL COMMANDS";
      `P "Invoked by dune rules or by $(b,fennec dev) itself — not run by hand." ]
  in
  let info = Cmd.info "fennec" ~version ~doc ~man in
  let default =
    (* bare `fennec` is the human landing page → the guide, pretty-printed on a colour TTY (raw
       markdown when piped). `fennec skill` keeps the canonical raw markdown for agents. *)
    Term.(const (fun () -> print_string (Fennec_dev.Skill_doc.render_human ()); 0) $ const ())
  in
  Cmd.group info ~default [ build_cmd; release_cmd; image_cmd; dev_cmd; new_cmd; add_cmd; clean_cmd; discover_cmd; console_cmd; doctor_cmd; agent_cmd; skill_cmd; test_cmd; gen_doctests_cmd; worker_cmd; mlx_pp_cmd; route_gen_cmd; style_extract_cmd ]

let () =
  match Array.to_list Sys.argv with
  (* not a command for the parser: the options that follow are the held program's *)
  | _ :: command :: mark :: program when command = Fennec_dev.Lifeline.command -> exit (Fennec_dev.Lifeline.hold ~mark program)
  | _ ->
    (* what the machine refuses (a folder that cannot be written, a full disk) is no mistake of fennec's, and is told as what
       it is; one who asks for backtraces gets the exception *)
    let refused what why = Printf.eprintf "fennec: %s%s\n%!" what why; 1 in
    exit
      (match Cmd.eval' ~catch:false main_cmd with
       | code -> code
       | exception Sys_error why when not (Printexc.backtrace_status ()) -> refused "" why
       | exception Unix.Unix_error (why, call, what) when not (Printexc.backtrace_status ()) ->
         refused ((if what = "" then call else what) ^ ": ") (Unix.error_message why))
