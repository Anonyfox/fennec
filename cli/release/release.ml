(* See release.mli. The pipeline that ties the focused modules together:

     Target.resolve  →  Build.run  →  gate (Lean + Verify)  →  Stage.run  →  Contract

   Each step short-circuits with an actionable message; only a fully built, prod-lean, embed-verified
   artifact gets staged. The gate is the value: it refuses to ship a binary that links the heavy test
   machinery (Lean) or that compiled fine but baked in no web root (Verify) — the two silent prod
   failures a plain `dune build --profile release` would let through.

   I/O contract: progress + the deploy contract go to STDOUT (so `--check`'s verdict and the contract
   are pipeable in CI); every diagnostic + warning goes to STDERR (via {!err} / [Printf.eprintf]). *)

type opts = {
  outdir : string;
  docker : bool;
  strip : bool;
  check_only : bool;
  targets : string list;  (* --target; empty ⇒ build for THIS host (no Docker) *)
  image : string option;  (* --image TAG; with --target, emit a runtime image instead of a loose binary *)
  build_image : string option;  (* --build-image; the cross-build base (default Cross.default_base) *)
}

let err fmt = Printf.ksprintf (fun s -> Printf.eprintf "fennec release: %s\n%!" s; 1) fmt

(* the build + verification gate: [Ok embedded] (embedded = file count, or None for an API/SSR-only
   server), or [Error message] naming exactly what is wrong and how to fix it. *)
let gate (t : Target.t) : (int option, string) result =
  match Lean.scan ~exe:t.Target.built_exe with
  | Error msg -> Error (Printf.sprintf "could not read the built binary at %s: %s" t.Target.built_exe msg)
  | Ok (Lean.Leaked needles) ->
    Error
      (Printf.sprintf
         "the server has test code in it: %s.\n\
         \  Tests that stand in the code leave with hunt.ppx in (preprocess (pps …)). So something names a module of hunt outside of\n\
         \  a test, or lists `hunt` in the libraries of a server."
         (String.concat ", " needles))
  | Ok Lean.Clean -> (
    (* deployability: a non-system shared library must exist on the deploy box — say which, loudly
       (not fatal: a Debian box has libgmp; a distroless/macOS one without Homebrew does not) *)
    (match Portable.foreign ~exe:t.Target.built_exe with
     | [] -> ()
     | libs ->
       Printf.eprintf
         "fennec release: warning: the binary links non-system shared libraries the deploy box must have: %s\n%!"
         (String.concat ", " libs));
    match Verify.assets t with
    | _ when Verify.source_maps t <> [] ->
      Error
        (Printf.sprintf
           "%s carries its source map, and that has the text of all your sources, also of what stands in web/ for the\n\
           \  server alone. Take the source map out of the release profile (js_of_ocaml's `sourcemap` in your dune files)."
           (String.concat ", " (Verify.source_maps t)))
    | Verify.Embedded n -> Ok (Some n)
    | Verify.No_webroot -> Ok None
    | Verify.Stub ->
      Error
        "built --profile release but assets.ml is the dev stub — the web-root embed rule did not run.\n\
        \  Add the release embed rule to your app's dune (next to the webroot rule):\n\
        \    (rule (target assets.ml) (enabled_if (= %{profile} release)) (deps webroot)\n\
        \     (action (run %{bin:fennec} build -o webroot --embed assets.ml)))")

(* stage the artifact + emit the contract (and Dockerfile). Reached only once the gate is green. *)
let finish opts (t : Target.t) (embedded : int option) : int =
  match Stage.run ~built_exe:t.Target.built_exe ~outdir:opts.outdir ~name:t.Target.name ~strip:opts.strip with
  | Error e -> err "staging failed: %s" e
  | Ok staged ->
    if opts.docker then begin
      (* Contract.dockerfile normalizes the COPY path (drops a leading ./), so we pass it raw *)
      let bin = Filename.concat opts.outdir t.Target.name in
      try
        Out_channel.with_open_bin "Dockerfile" (fun oc ->
            Out_channel.output_string oc (Contract.dockerfile ~name:t.Target.name ~bin));
        Printf.printf "  wrote ./Dockerfile\n"
      with Sys_error msg -> Printf.eprintf "fennec release: could not write Dockerfile: %s\n%!" msg
    end;
    (* asked with nothing said, so it is what is needed and not how this machine is *)
    let asked = Fennec_dev.Command.run [ "/usr/bin/env"; "-i"; staged.Stage.path; "settings" ] in
    print_string (Contract.render ~path:staged.Stage.path ~bytes:staged.Stage.bytes ~embedded ~settings:asked.out);
    0

let run_host opts (t : Target.t) : int =
  Printf.printf "fennec release: building %s (profile %s)…\n%!" t.Target.name Fennec_dev.Build_dir.release_profile;
  let workspace =
    match Static_link.prepare ~root:t.Target.root with
    | Static_link.Workspace w -> Some w
    | Static_link.Skipped why -> Printf.eprintf "fennec release: not linking GMP statically — %s\n%!" why; None
  in
  match Result.bind (Build.run ?workspace ~root:t.Target.root ~target:t.Target.exe_target ()) (fun () -> gate t) with
  | Error why -> err "%s" why
  | Ok embedded when opts.check_only ->
    Printf.printf "fennec release: ✓ %s is prod-lean and %s (checked — nothing staged)\n%!" t.Target.name
      (match embedded with Some n -> Printf.sprintf "embeds %d asset(s)" n | None -> "API/SSR-only");
    0
  | Ok embedded -> finish opts t embedded

(* ── cross-platform builds (Docker) ─────────────────────────────────────────────────────────────── *)

(* per-Dockerfile ignore so the build context skips the heavy / irrelevant trees (BuildKit reads
   `<dockerfile>.dockerignore`); without it `COPY . .` would ship _build/.git/node_modules into Docker *)
let dockerignore = "**/_build\n.git\ndist\n**/.fennec/*\n!**/.fennec/app.dune\nnode_modules\n_opam\n*.install\n"

(* one target: write the generated Dockerfile (+ its .dockerignore) under .fennec/release/ and run buildx
   with the whole project as the build context. Docker's output streams through. *)
let cross_one ~root ~base ~(t : Target.t) ~(output : Cross.output) (p : Cross.platform) : bool =
  let dir = Filename.concat root ".fennec/release" in
  Util.mkdir_p dir;
  let dockerfile = Filename.concat dir (Cross.slug p ^ ".Dockerfile") in
  let write path s = Out_channel.with_open_bin path (fun oc -> Out_channel.output_string oc s) in
  write dockerfile (Cross.build_dockerfile ~base ~exe_target:t.Target.exe_target ~name:t.Target.name ~output);
  write (dockerfile ^ ".dockerignore") dockerignore;
  Printf.printf "fennec release: cross-building %s for %s …\n%!" t.Target.name (Cross.docker_platform p);
  Sys.command (Cross.buildx_command ~platform:p ~dockerfile ~context:root ~output) = 0

let run_cross opts (targets : Cross.platform list) (t : Target.t) : int =
  match Cross.docker_available () with
  | Error e -> err "%s" e
  | Ok () ->
    let base = Option.value opts.build_image ~default:Cross.default_base in
    let multi = List.length targets > 1 in
    let output_for (p : Cross.platform) : Cross.output =
      match opts.image with
      | Some tag -> Cross.To_image (if multi then tag ^ "-" ^ p.Cross.arch else tag)
      | None -> Cross.To_dir (Filename.concat opts.outdir (Cross.slug p))
    in
    let results = List.map (fun p -> let out = output_for p in (p, out, cross_one ~root:t.Target.root ~base ~t ~output:out p)) targets in
    Printf.printf "\n";
    List.iter
      (fun (p, out, ok) ->
        let where = match out with Cross.To_image tag -> "image " ^ tag | Cross.To_dir d -> Filename.concat d t.Target.name in
        Printf.printf "  %s  %s → %s\n" (if ok then "\xe2\x9c\x93" else "\xe2\x9c\x97") (Cross.docker_platform p) where)
      results;
    let failed = List.filter (fun (_, _, ok) -> not ok) results in
    if failed = [] then 0
    else (Printf.eprintf "fennec release: %d of %d target(s) failed (see the build output above)\n%!" (List.length failed) (List.length targets); 1)

(* Anybody can read a script. That a page is closed keeps its data, and not its code. *)
let tell_of_the_carried home =
  match Fennec_routes.Table.carried home with
  | [] | (exception Failure _) -> ()
  | pages ->
    Printf.eprintf
      "fennec release: note: the code of these pages is in the script of their app, and others get that, too:\n  %s\n  Their data is safe. If the code tells something that those must not know, give the page a `load` (it has a script of its\n  own then), or put it into an app of its own.\n%!"
      (String.concat "\n  " pages)

let run opts : int =
  let for_the_app release =
    match Target.resolve () with
    | Error why -> err "%s" why
    | Ok t -> Sys.chdir t.Target.home; tell_of_the_carried t.Target.home; release t (* dist/ and the Dockerfile are the app's, whichever folder of it this is *)
  in
  match opts.targets, opts.image with
  | [], Some _ -> err "--image requires --target (it builds the image inside Docker for a target platform)"
  | [], None -> for_the_app (run_host opts)
  | targets, _ -> (
    match Cross.parse_targets targets with
    | Error why -> err "%s" why
    | Ok targets -> for_the_app (run_cross opts targets))
