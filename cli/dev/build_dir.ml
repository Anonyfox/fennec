(* See README.md (the package map). Per-profile BUILD DIRECTORIES — cargo's `target/{debug,release}`
   for dune.

   The dev loop builds in the `fastdev` profile (byte, fast relink + the warm test worker); `dune build`
   / `dune runtest` / `fennec test` build in `dev` (native). With ONE shared `_build/default` those two
   flag-sets invalidate each other, so every switch between `fennec dev` and a normal build forced a
   full workspace rebuild. The fix is to give each profile its OWN build root, so both stay warm.

   The mechanism is dune's [DUNE_BUILD_DIR] env var (honoured by EVERY dune invocation — the watch, the
   worker build, `dune describe`), so the supervisor sets it once and nothing has to thread a
   [--build-dir] flag. These helpers compute the matching on-disk paths the supervisor and the warm
   worker machinery read back. [root] is always the absolute workspace root ([Sys.getcwd ()]).

   Layout (cargo-style, all gitignored under `_build/`):
     dev / default  ->  _build/default/…        (DUNE_BUILD_DIR unset: dune's own default; shared with
                                                  `dune build` so they never rebuild each other)
     fastdev        ->  _build/fastdev.noindex/default/… (isolated; an ABSOLUTE DUNE_BUILD_DIR — dune
                                                  rejects a RELATIVE build dir nested under `_build`)
     release        ->  _build/release.noindex/default/… (`fennec release`; isolated the same way)

   The isolated roots are named `<profile>.noindex`. Spotlight indexes every file a build writes —
   measured ~0.65 CPU-seconds per dev-loop rebuild of the site example, re-reading megabytes of
   bundles nobody will ever search — and a `.noindex` directory is the exclusion macOS honours (a
   `.metadata_never_index` marker inside one is ignored; verified). The name is inert everywhere else.
   `_build/default` stays dune's own, exactly what a bare `dune build` uses. *)

let rec workspace_root dir =
  let parent = Filename.dirname dir in
  let above = if parent = dir then None else workspace_root parent in
  let marked = List.exists (fun f -> Sys.file_exists (Filename.concat dir f)) [ "dune-project"; "dune-workspace" ] in
  if above = None && marked then Some dir else above

let%test "workspace_root: the outermost project, as for dune" =
  let app = Filename.temp_dir "fennec-root" "" in
  let inner = Filename.concat app "lib" in
  Unix.mkdir inner 0o755;
  let projects = List.map (fun dir -> Filename.concat dir "dune-project") [ app; inner ] in
  List.iter (fun file -> Out_channel.with_open_bin file ignore) projects;
  let found = workspace_root inner in
  List.iter Sys.remove projects;
  List.iter Unix.rmdir [ inner; app ];
  found = Some app

(* Every command that asks dune something asks here first. An app from before this version of the program gets its rules anew then. *)
let here () =
  let folder = Sys.getcwd () in
  let root = workspace_root folder in
  Option.iter (fun root -> App_dune.renew_around ~root folder) root;
  Option.to_result root
    ~none:"not inside a project (no dune-project found here or above). Run it from your Fennec app, or start one: fennec new NAME"

(* an isolated build root fennec owns *)
let isolated ~root name = Filename.concat (Filename.concat root "_build") (name ^ ".noindex")

(* a root an older fennec left under the plain name is RENAMED into place the first time it is needed —
   one syscall, never an orphaned copy of the old tree left behind on disk. It does NOT stay warm: dune
   and cargo key their state on absolute paths, so the first build after the move is a full one (~3 min
   on this monorepo, the Rust/Go buildkit included) — once. Called where a build into the root starts,
   after any previous dev session was reaped. *)
let adopt_legacy ~root name =
  let target = isolated ~root name and legacy = Filename.concat (Filename.concat root "_build") name in
  if (not (Sys.file_exists target)) && Sys.file_exists legacy && Sys.is_directory legacy then
    try Sys.rename legacy target with Sys_error _ -> ()

let%test "an older fennec's plain-named root is renamed into place once — never orphaned, never clobbered [budget 1000ms: files on disk]" =
  let root = Filename.concat (Filename.get_temp_dir_name ()) (Printf.sprintf "fennec-bd-%d" (Unix.getpid ())) in
  let mk d = try Sys.mkdir d 0o755 with Sys_error _ -> () in
  (* in-process (a [rm -rf] spawn costs ~25 ms, past the unit budget) *)
  let rec rm p =
    match Sys.is_directory p with
    | true -> Array.iter (fun e -> rm (Filename.concat p e)) (Sys.readdir p); Sys.rmdir p
    | false -> Sys.remove p
    | exception Sys_error _ -> ()
  in
  (* a fresh tree: a pid is reused across runs, and a leftover adopted root would make the rename a no-op *)
  rm root;
  mk root; mk (Filename.concat root "_build"); mk (Filename.concat root "_build/fastdev");
  Out_channel.with_open_bin (Filename.concat root "_build/fastdev/marker") (fun oc -> output_string oc "warm");
  adopt_legacy ~root "fastdev";
  let moved = Sys.file_exists (Filename.concat root "_build/fastdev.noindex/marker") && not (Sys.file_exists (Filename.concat root "_build/fastdev")) in
  (* a second legacy dir appearing later (an old binary ran again) never replaces the adopted root *)
  mk (Filename.concat root "_build/fastdev");
  adopt_legacy ~root "fastdev";
  let kept = Sys.file_exists (Filename.concat root "_build/fastdev.noindex/marker") in
  rm root;
  moved && kept

(* The active build profile, from FENNEC_DEV_PROFILE. Default is `dev` — the STANDARD `_build/default`
   that `dune build` / `dune runtest` / `fennec test` use. Only `fennec dev` opts into `fastdev` (it
   sets FENNEC_DEV_PROFILE explicitly before booting the supervisor), so every OTHER entry point —
   `fennec test`, the inline tests, the warm-worker drive test — resolves the default dir with no env
   fiddling. That keeps this module the single source of truth for "which build dir am I in". *)
let profile () = match Sys.getenv_opt "FENNEC_DEV_PROFILE" with Some p when p <> "" -> p | _ -> "dev"

let is_default_profile p = p = "dev" || p = "default"

let source_folder ~root built =
  let built = if String.starts_with ~prefix:(root ^ "/") built then String.sub built (String.length root + 1) (String.length built - String.length root - 1) else built in
  match String.split_on_char '/' built with
  | "_build" :: _context :: (_ :: _ as below) -> Filename.dirname (String.concat "/" below)
  | _ -> Filename.dirname built

let%test "a built file is from the source folder of the same name" =
  source_folder ~root:"/w" "/w/_build/default/apps/blog/server.bc" = "apps/blog"
  && source_folder ~root:"/w" "_build/default/server.bc" = "." && source_folder ~root:"/w" "bin/server.bc" = "bin"

(* EVERY dune command the dev loop runs carries this flag. A build dir is bound to ONE profile: a dune
   invocation under another profile (even a read-only `dune describe` — it preprocesses to answer)
   re-runs every ppx in the workspace for that profile and flips the dir. `fennec dev` booted a
   describe without it between two with it: 24 s + 23 s of ppx churn before the watch started
   (measured on this monorepo; cosmolytic's 11–57 s boots). *)
let profile_flag () = [ "--profile"; profile () ]

(* drive [retarget] under a chosen profile, restoring the env afterwards (inline tests share a process) *)
let%fixture with_profile p f =
  let saved = Sys.getenv_opt "FENNEC_DEV_PROFILE" in
  Fun.protect
    ~finally:(fun () -> match saved with Some v -> Unix.putenv "FENNEC_DEV_PROFILE" v | None -> Unix.putenv "FENNEC_DEV_PROFILE" "")
    (fun () -> Unix.putenv "FENNEC_DEV_PROFILE" p; f ())

let%test "profile_flag names the ACTIVE profile (the dir's one profile)" =
  with_profile "fastdev" profile_flag = [ "--profile"; "fastdev" ] && with_profile "" profile_flag = [ "--profile"; "dev" ]

(* the profile `fennec dev` runs under: `fastdev` (dev minus -g, fast relinks + isolated build dir) by
   default, or `dev` with --debug (restores -g backtraces, shares `_build/default`). The dev command
   exports this as FENNEC_DEV_PROFILE before booting the supervisor; {!profile} then reads it back. This
   is the ONLY place the "fastdev" name lives. *)
let dev_loop_profile ~debug = if debug then "dev" else "fastdev"

(* what to export as DUNE_BUILD_DIR, or [None] to leave dune on its standard `_build` (the [dev] case,
   so the dev loop SHARES artifacts with `dune build`). For any other profile, an ABSOLUTE
   `<root>/_build/<profile>.noindex` — absolute because dune refuses a relative build dir under `_build`. *)
let dune_build_dir ~root =
  let p = profile () in
  if is_default_profile p then None else Some (isolated ~root p)

(* the build CONTEXT directory (where artifacts actually land), ALWAYS absolute — used to find runner
   exes, the worker .bc, and to prefix the worker's workspace-relative load chain. *)
let context_dir ~root =
  match dune_build_dir ~root with Some d -> Filename.concat d "default" | None -> Filename.concat (Filename.concat root "_build") "default"

let in_build_root ~root name = Filename.concat (Filename.dirname (context_dir ~root)) name
let dune_record ~root = in_build_root ~root ".db"
let watching ~root = in_build_root ~root ".fennec-watching"

(* Dune lets nobody else into a build folder while it builds there, and has its number in the lock for so long. *)
let is_taken folder =
  match In_channel.with_open_bin (Filename.concat folder ".lock") In_channel.input_all with
  | exception Sys_error _ -> false
  | holder -> (
    match int_of_string_opt (String.trim holder) with
    | None -> false
    | Some pid -> ( match Unix.kill pid 0 with () -> true | exception Unix.Unix_error (error, _, _) -> error = EPERM))

let%test "a build folder is taken while the dune in its lock runs" =
  let folder = Filename.temp_dir "fennec-lock" "" in
  let lock = Filename.concat folder ".lock" in
  let taken_by holder = Out_channel.with_open_bin lock (fun out -> output_string out holder); is_taken folder in
  let nobody = is_taken folder in
  let ended = Unix.create_process "true" [| "true" |] Unix.stdin Unix.stdout Unix.stderr in
  ignore (Unix.waitpid [] ended);
  let said = List.map taken_by [ ""; string_of_int (Unix.getpid ()) ^ "\n"; string_of_int ended ] in
  Sys.remove lock; Unix.rmdir folder;
  (not nobody) && said = [ false; true; false ]

let patience = 120.

(* Of several fennecs one at a time: two that start in the same moment both find dune's folder free, and by the time that one is
   refused the other may have ended. The system lets go of the file when its process ends, however it does. *)
let alone folder ~waiting run =
  match Unix.openfile (Filename.concat folder ".fennec-turn") [ O_CREAT; O_RDWR; O_CLOEXEC ] 0o644 with
  | exception Unix.Unix_error _ -> run ()  (* nothing is built yet *)
  | turn ->
    let rec wait () = try Unix.lockf turn F_LOCK 0 with Unix.Unix_error (EINTR, _, _) -> wait () in
    Fun.protect ~finally:(fun () -> Unix.close turn) (fun () ->
        (try Unix.lockf turn F_TLOCK 0 with Unix.Unix_error ((EAGAIN | EACCES), _, _) -> waiting (); wait ());
        run ())

(* a dune that somebody starts by hand knows nothing of that *)
let rec after_others folder ~waiting ~worked dune =
  if is_taken folder then begin
    waiting ();
    let until = Unix.gettimeofday () +. patience in
    while is_taken folder && Unix.gettimeofday () < until do Command.sleep 0.1 done
  end;
  let was_free = not (is_taken folder) in
  let ended = dune () in
  if worked ended || (not was_free) || not (is_taken folder) then ended else after_others folder ~waiting ~worked dune

let one_after_another folder ~waiting ~worked dune = alone folder ~waiting (fun () -> after_others folder ~waiting ~worked dune)

let in_turn ~context ~worked dune =
  let waiting () = Printf.eprintf "fennec: another dune is building here, waiting for it\n%!" in
  one_after_another (Filename.dirname context) ~waiting ~worked dune

(* `fennec release` builds the native production artifact under `--profile release`, in its OWN build
   root `_build/release.noindex` (cargo's target/release). A build dir is bound to one profile: sharing
   `_build/default` with `dev` made every release flip it, so the next `dune build` / `fennec test`
   re-ran every ppx and rebuilt the workspace (and the next release rebuilt it back). These are
   deliberately env-INDEPENDENT (they do NOT read FENNEC_DEV_PROFILE): a `fennec release` must locate its
   artifact even when invoked from inside a dev session whose environment carries a fastdev
   DUNE_BUILD_DIR. *)
let release_profile = "release"

let release_build_dir ~root = isolated ~root release_profile
let prepare_release ~root = adopt_legacy ~root release_profile
let release_context_dir ~root = Filename.concat (release_build_dir ~root) "default"

(* `dune describe` runs in its OWN build dir, `_build/describe.noindex`: a build dir is locked by the
   `dune build --watch` that owns it, so a describe against the dev loop's dir fails for as long as the
   dev server runs — the library graph could only be read once, at boot, and a library added later was
   invisible to the warm test worker (its suites fell back to a cold run, ~10 s). Describing needs no
   build artifacts, so a dir of its own is lock-free at any moment (~0.4 s). dune's canonical form names
   a path as it is, one with a blank in it too. *)
let describe_dir ~root = isolated ~root "describe"
let describe_prefix ~root = Filename.concat (describe_dir ~root) "default/"
let describe_env ~root = [ ("DUNE_BUILD_DIR", describe_dir ~root) ]
let describe args = [ "dune"; "describe" ] @ args @ ("--format" :: "csexp" :: profile_flag ())

(* it takes a second, and so does whoever is before it: not worth a word *)
let ask ~root args =
  let there folder = try Unix.mkdir folder 0o755 with Unix.Unix_error _ -> () in
  there (Filename.concat root "_build"); there (describe_dir ~root);
  one_after_another (describe_dir ~root) ~waiting:ignore ~worked:Command.succeeded (fun () -> Command.run ~env:(describe_env ~root) (describe args))

(* export DUNE_BUILD_DIR into THIS process's env so every dune child (watch, worker build, describe)
   builds into the per-profile root. A no-op for the [dev] profile (dune's default is already right). *)
let export ~root =
  match dune_build_dir ~root with Some d -> adopt_legacy ~root (profile ()); Unix.putenv "DUNE_BUILD_DIR" d | None -> ()

(* re-point a path under the standard `_build/default/` at the active build context:
   `…/_build/default/x` -> `<context_dir>/x`. Left unchanged off the default build dir, or for a path
   that isn't under `_build/default/`.

   CRITICAL: discovery hands the supervisor an ABSOLUTE exe (`<root>/_build/default/<src>/<name>.bc`,
   see {!Discover}) and the dev command chdirs to that same root before running, so the ABSOLUTE form
   is the one that actually re-points the running server (and, via `dirname exe`, the webroot it
   serves). Matching only the workspace-relative `_build/default/` form silently ran the server out of
   `_build/default` while the watch rebuilt `_build/fastdev` — so frontend edits never reached the
   served bundle (livereload was dead). We handle both forms. *)
let retarget ~root path =
  match dune_build_dir ~root with
  | None -> path
  | Some _ ->
    let ctx = context_dir ~root in
    let starts_with s pfx = String.length s >= String.length pfx && String.sub s 0 (String.length pfx) = pfx in
    let move pfx = Filename.concat ctx (String.sub path (String.length pfx) (String.length path - String.length pfx)) in
    let abs_pfx = root ^ "/_build/default/" in
    if starts_with path abs_pfx then move abs_pfx
    else if starts_with path "_build/default/" then move "_build/default/"
    else path

let%test "retarget: ABSOLUTE _build/default exe -> active context (the livereload fix)" =
  with_profile "fastdev" (fun () ->
      retarget ~root:"/ws" "/ws/_build/default/examples/site/server.bc"
      = "/ws/_build/fastdev.noindex/default/examples/site/server.bc")

let%test "retarget: workspace-relative form still works" =
  with_profile "fastdev" (fun () -> retarget ~root:"/ws" "_build/default/a/b.bc" = "/ws/_build/fastdev.noindex/default/a/b.bc")

let%test "retarget: a path outside _build/default is unchanged" =
  with_profile "fastdev" (fun () -> retarget ~root:"/ws" "/somewhere/else/x" = "/somewhere/else/x")

let%test "retarget: default profile is a no-op (shares _build/default)" =
  with_profile "dev" (fun () -> retarget ~root:"/ws" "/ws/_build/default/x.bc" = "/ws/_build/default/x.bc")

(* the shell command that builds [targets] exactly as a default `fennec dev` will — its profile, its
   isolated build dir. `fennec test system` runs it before any scenario: every scenario spawns a real
   `fennec dev`, which must find that build WARM — a cold one outlasts a scenario's boot wait, and a
   scenario that kills its dev server mid-cold-build can leave dune's database in that dir inconsistent
   (a source copy dune no longer refreshes). *)
let dev_loop_build_command ~root targets =
  let p = dev_loop_profile ~debug:false in
  let dir = if is_default_profile p then "" else "DUNE_BUILD_DIR=" ^ Filename.quote (isolated ~root p) ^ " " in
  dir ^ "dune build --profile " ^ Filename.quote p ^ " " ^ String.concat " " (List.map Filename.quote targets)

let%test "the dev loop's build command: its profile, its isolated dir" =
  dev_loop_build_command ~root:"/ws" [ "@examples/site/dev" ]
  = "DUNE_BUILD_DIR='/ws/_build/fastdev.noindex' dune build --profile 'fastdev' '@examples/site/dev'"
