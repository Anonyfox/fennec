(** Fennec Buildkit — an in-process JavaScript bundler (esbuild) and CSS/SCSS
    processor (Lightning CSS + grass), statically linked into your OCaml binary as
    native libraries. No node, no subprocess, no second-language runtime: just
    OCaml calls into warm Go/Rust code.

    {1 Why}

    Driving a frontend build pipeline from OCaml usually means shelling out to
    node tooling. Buildkit removes that entirely — the bundler and CSS engine are
    linked in, so [Esbuild.build]/[Css.scss] are plain function calls. The native
    archives are compiled for your platform automatically at build time; consumers
    of this library need no extra steps.

    {1 Example}
    {[
      (* one-shot production bundle *)
      let js = Fennec_buildkit.Esbuild.build ~entry:"app.js" ~minify:true () in

      (* a warm context for fast incremental rebuilds (dev servers) *)
      let ctx = Fennec_buildkit.Esbuild.create ~entry:"app.js" () in
      let js = Fennec_buildkit.Esbuild.rebuild ctx in    (* ~ms, reuses parse work *)
      Fennec_buildkit.Esbuild.dispose ctx;

      (* SCSS -> minified CSS *)
      let css = Fennec_buildkit.Css.scss ~minify:true ".a{ &:hover{ color:red } }" in
    ]} *)

module Esbuild = struct
  (** An opaque, warm build context. Subsequent {!rebuild}s reuse parse work, so
      incremental rebuilds are typically single-digit milliseconds. *)
  type ctx = int

  external _create : string -> int = "fennec_bk_ctx_create"
  external _rebuild : int -> string = "fennec_bk_ctx_rebuild"
  external _dispose : int -> unit = "fennec_bk_ctx_dispose"

  let json_opts ~entry ~format ~global_name ~external_ ~minify ~sourcemap ~banner =
    let ext = String.concat "," (List.map (Printf.sprintf "%S") external_) in
    Printf.sprintf
      {|{"entry":%S,"format":%S,"globalName":%S,"external":[%s],"minify":%b,"sourcemap":%b,"banner":%S}|}
      entry format global_name ext minify sourcemap banner

  (** Create a build context.
      @param entry path to the entry module (bundling follows its imports).
      @param format ["iife"] (default), ["esm"], or ["cjs"].
      @param global_name IIFE global to expose the entry's exports as.
      @param external_ import paths to leave unbundled (e.g. ["react"]).
      @param minify minify whitespace + identifiers + syntax.
      @param sourcemap inline source map.
      @param banner text prepended to the output (e.g. a runtime shim). *)
  let create ?(format = "iife") ?(global_name = "") ?(external_ = []) ?(minify = false)
      ?(sourcemap = false) ?(banner = "") ~entry () : ctx =
    let h = _create (json_opts ~entry ~format ~global_name ~external_ ~minify ~sourcemap ~banner) in
    if h < 0 then failwith "fennec-buildkit: failed to create esbuild context";
    h

  (** Create a context directly from a pre-encoded options JSON (as produced by
      {!json_opts}). Used by the dev build worker so a warm rebuild uses the exact
      same options — and therefore yields byte-identical output — as the cold path. *)
  let create_json (opts_json : string) : ctx =
    let h = _create opts_json in
    if h < 0 then failwith "fennec-buildkit: failed to create esbuild context";
    h

  (** Rebuild the bundle, returning the bytes.
      @raise Failure with esbuild's formatted message on a build error. *)
  let rebuild (c : ctx) : string = _rebuild c

  (** Release a context. *)
  let dispose (c : ctx) : unit = _dispose c

  (** One-shot: create, build once, dispose; returns the bundle bytes. *)
  let build ?format ?global_name ?external_ ?minify ?sourcemap ?banner ~entry () : string =
    let c = create ?format ?global_name ?external_ ?minify ?sourcemap ?banner ~entry () in
    Fun.protect ~finally:(fun () -> dispose c) (fun () -> rebuild c)

  let%test_unit "a script and what it imports are one, the same each time [budget 400ms: starts the bundler]" =
    Hunt_unit.with_files [ ("util.js", "export const greet = (n) => 'hi ' + n;"); ("app.js", "import { greet } from './util.js';\nglobalThis.said = greet('fox');\n") ] @@ fun dir ->
    let entry = Filename.concat dir "app.js" in
    let bundle = build ~entry () in
    Hunt_unit.check "with what it imports" (Hunt_unit.contains bundle "hi " && Hunt_unit.contains bundle "said" && not (Hunt_unit.contains bundle "import "));
    Hunt_unit.check "smaller when minified" (String.length (build ~entry ~minify:true ()) < String.length bundle);
    let warm = create ~entry () in
    let first = rebuild warm in
    Hunt_unit.check "from a warm context, too" (first = bundle && rebuild warm = bundle);
    dispose warm

  let%test "a mistake in a script has its place [budget 400ms: starts the bundler]" =
    Hunt_unit.with_files [ ("bad.js", "// two\nimport { x } from './does_not_exist.js';\n") ] @@ fun dir ->
    match Hunt_unit.raised (build ~entry:(Filename.concat dir "bad.js")) with
    | Some (Failure why) -> Hunt_unit.contains why "bad.js\", line 2, characters 18-39:\nError: Could not resolve"
    | _ -> false
end

module Css = struct
  external _transform : string -> int -> string = "fennec_bk_css"
  external _scss : string -> int -> string = "fennec_bk_scss"
  external _scss_path : string -> int -> string = "fennec_bk_scss_path"
  external _bundle_path : string -> int -> string = "fennec_bk_css_bundle_path"

  (** Optimize modern CSS — flatten nesting, reduce [calc()], dedupe, and
      (optionally) minify. *)
  let transform ?(minify = true) (src : string) : string = _transform src (if minify then 1 else 0)

  (** Compile SCSS source text (variables, mixins, [@for], functions,
      interpolation) to CSS via grass, then optimize/minify via Lightning CSS. *)
  let scss ?(minify = true) (src : string) : string = _scss src (if minify then 1 else 0)

  (** Compile a SCSS *file* by path: [@use]/[@import] resolve relative to the
      file (so a component's stylesheet can live next to it and be pulled in by
      an app's entry sheet), then optimize/minify. *)
  let scss_path ?(minify = true) (path : string) : string =
    _scss_path path (if minify then 1 else 0)

  (** Bundle a pure-CSS *file* by path: every [@import] (including [@import "…" layer(…)]) is resolved
      recursively from disk into ONE flat sheet (Lightning CSS Bundler), then optimized/minified — the
      modern-CSS twin of {!scss_path}. After bundling there are no [@import]s left (no runtime fetches),
      so an app's [main.css] acts as an ordering manifest of [@layer] + [@import]s. *)
  let bundle_path ?(minify = true) (path : string) : string =
    _bundle_path path (if minify then 1 else 0)

  let%test "styles get short, and SCSS becomes styles" =
    let short = transform ".a { color: #ffffff; }" and nested = scss "$c: red;\n.btn { color: $c; &:hover { color: darken($c, 10%); } }" in
    (Hunt_unit.contains short "#fff" || Hunt_unit.contains short "white") && Hunt_unit.contains nested ".btn" && Hunt_unit.contains nested ":hover"

  let%test_unit "a mistake in a sheet has its place" =
    let told compile name text ~at what =
      Hunt_unit.with_files [ (name, text) ] @@ fun dir ->
      let sheet = Filename.concat dir name in
      let place = Printf.sprintf "File \"%s\", line %s:\nError: %s" sheet at what in
      Hunt_unit.check what (match Hunt_unit.raised (fun () -> compile sheet) with Some (Failure why) -> Hunt_unit.contains why place | _ -> false)
    in
    told bundle_path "bad.css" ".a { color: red }\n.b { color red }\n" ~at:"2, characters 10-11" "Unexpected token Ident(\"red\")";
    told bundle_path "lone.css" "@layer a;\n@import \"./nowhere.css\";\n" ~at:"2, characters 0-1" "No such file";
    told scss_path "bad.scss" "$c: red;\n.a { color: $d }\n" ~at:"2, characters 12-13" "Undefined variable"
end

(** Cross-platform filesystem events (the Rust [notify] crate: FSEvents / inotify
    / kqueue / Windows). Lets a tool react to a finished build the instant the OS
    reports it — no polling. A handle is an opaque pointer carried as a nativeint;
    [0n] means watching is unavailable on this platform, so the caller should fall
    back to a poll. *)
module Watch = struct
  type t = nativeint

  external _start : string -> int -> nativeint = "fennec_bk_watch_start"
  external _add : nativeint -> string -> int -> int = "fennec_bk_watch_add"
  external _wait : nativeint -> int -> int = "fennec_bk_watch_wait"
  external _free : nativeint -> unit = "fennec_bk_watch_free"

  (** Watch [dir] for filesystem events. [recursive] defaults to false. *)
  let start ?(recursive = false) (dir : string) : t = _start dir (if recursive then 1 else 0)

  (** Add another [dir] to an existing watcher; all paths feed one event stream.
      Returns whether it was added. *)
  let add (h : t) ?(recursive = false) (dir : string) : bool =
    _add h dir (if recursive then 1 else 0) = 1

  (** Whether a watcher was created; if not, poll instead. *)
  let available (h : t) : bool = h <> 0n

  (** Block until an event fires or [timeout_ms] elapses; [true] iff an event
      fired. The blocking wait releases the OCaml runtime lock. *)
  let wait (h : t) ~timeout_ms : bool = _wait h timeout_ms = 1

  let free (h : t) : unit = _free h
end

(** Local image processing — decode a common format, optionally resize / center-crop, and re-encode to
    a web format. Powers the [fennec image] subcommand via the vendored Rust [image] + libwebp engine.
    The {e typed} surface (formats, geometry, fit) lives in the [fennec_image] library; here we expose
    only the raw binary seam: encoded input bytes + a target-format name + a [k=v;…] options string in,
    encoded bytes out. *)
module Image = struct
  external _process : bytes -> string -> string -> bytes = "fennec_bk_image_process"

  (** [process ~input ~format ~opts] decodes [input] (by content), applies [opts] — e.g.
      ["w=800;h=600;fit=cover;q=80;strip=1"], any subset, an absent key keeping the default — and
      re-encodes to [format] (one of ["jpeg"] / ["png"] / ["gif"] / ["webp"] / ["ico"]).
      @raise Failure with the engine's message on a decode/encode error. *)
  let process ~(input : bytes) ~(format : string) ~(opts : string) : bytes = _process input format opts

  (* that each format is made as asked is tested where these words are written, in cli/image *)
  let%test "what is no picture, and a format that is none, are failures" =
    let fails ?(input = "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"8\" height=\"8\"/>") format =
      match Hunt_unit.raised (fun () -> process ~input:(Bytes.of_string input) ~format ~opts:"") with Some (Failure _) -> true | _ -> false
    in
    fails ~input:"not an image" "png" && fails "tiff" && not (fails "png")
end

(** [brotli text] is the smallest form of it that a browser reads. It takes a second for half a megabyte, so it is for what is made once. *)
external brotli : string -> string = "fennec_bk_brotli"

let%test "a text gets small, and the empty one has a form, too" =
  String.length (brotli (String.concat "" (List.init 400 (fun _ -> "a fox in the desert "))))  < 80 && String.length (brotli "") = 1
