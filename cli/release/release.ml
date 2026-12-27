(* See release.mli.

   What the user waits for and what they get goes to stdout, so that it can be piped; what is wrong goes to stderr. *)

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
  let tried embedded = Result.map (fun said -> Printf.printf "fennec release: %s\n%!" said; embedded) (Tryout.run ~exe:t.Target.built_exe) in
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
    | Verify.Embedded n -> tried (Some n)
    | Verify.No_webroot -> tried None
    | Verify.Stub ->
      Error
        "the files of the pages are not in the program, so its .fennec/app.dune is not the one of this Fennec. Remove it: the next `fennec` command writes it.")

(* asked with nothing said, so it is what is needed and not how this machine is *)
let asked exe word = (Fennec_dev.Command.run [ "/usr/bin/env"; "-i"; exe; word ]).out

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
    print_string (Contract.render ~path:staged.Stage.path ~bytes:staged.Stage.bytes ~embedded ~settings:(asked staged.Stage.path "settings"));
    0

(* What it says of its data, against the release before. Only a release that is handed out is the one that the next is compared with. *)
let compare_data ~home ~is_kept now =
  let before = Kept_data.before ~home in
  let changes = match before with None -> None | Some before -> Kept_data.told (Kept_data.compare ~before ~now:(Kept_data.Shapes.of_text now)) in
  Option.iter (Printf.eprintf "fennec release: note: the data is not the same as in the release before:\n%s\n%!") changes;
  if is_kept && now <> "" then begin
    Kept_data.keep ~home now;
    if before = None || Option.map Kept_data.Shapes.to_text before <> Some now then Printf.printf "fennec release: %s says what the collections hold. Commit it with this release: the next one is compared with it.\n%!" Kept_data.file
  end

let run_host opts (t : Target.t) : int =
  Printf.printf "fennec release: building %s (profile %s)…\n%!" t.Target.name Fennec_dev.Build_dir.release_profile;
  let workspace =
    match Static_link.prepare ~root:t.Target.root () with
    | Static_link.Workspace w -> Some w
    | Static_link.Skipped why -> Printf.eprintf "fennec release: the program will need libraries of this machine: %s\n%!" why; None
  in
  match Result.bind (Build.run ?workspace ~root:t.Target.root ~target:t.Target.exe_target ()) (fun () -> gate t) with
  | Error why -> err "%s" why
  | Ok embedded when opts.check_only ->
    compare_data ~home:t.Target.home ~is_kept:false (asked t.Target.built_exe "collections");
    Printf.printf "fennec release: ✓ %s is prod-lean and %s (checked — nothing staged)\n%!" t.Target.name
      (match embedded with Some n -> Printf.sprintf "embeds %d asset(s)" n | None -> "API/SSR-only");
    0
  | Ok embedded ->
    compare_data ~home:t.Target.home ~is_kept:true (asked t.Target.built_exe "collections");
    finish opts t embedded

(* ── cross-platform builds (Docker) ─────────────────────────────────────────────────────────────── *)

(* What is built here stays here; BuildKit reads it as <dockerfile>.dockerignore *)
let dockerignore = "**/_build\n.git\ndist\n**/dist\n**/.env\n**/.fennec/*\n!**/.fennec/app.dune\n!.fennec/release/packages/*.opam\nnode_modules\n_opam\n*.install\n"

let cross_one ~(t : Target.t) ~dockerfile ~output (p : Cross.platform) =
  Sys.command (Cross.buildx_command ~platform:p ~dockerfile ~context:t.root ~output) = 0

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
    let dir = Filename.concat t.root ".fennec/release" in
    let dockerfile = Filename.concat dir "Dockerfile" in
    Util.mkdir_p dir;
    let write path text = Out_channel.with_open_bin path (fun file -> output_string file text) in
    match Packages.write ~root:t.root ~into:(Filename.concat dir "packages") with
    | Error why -> err "%s" why
    | Ok () ->
    write dockerfile (Cross.build_dockerfile ~base ~folder:(Filename.dirname t.exe_target) ~name:t.name);
    write (dockerfile ^ ".dockerignore") dockerignore;
    let build p =
      Printf.printf "fennec release: building %s for %s …\n%!" t.name (Cross.docker_platform p);
      let out = output_for p in
      (p, out, cross_one ~t ~dockerfile ~output:out p)
    in
    let results = List.map build targets in
    (* it says the same on every platform, so the first one is asked *)
    let says = Filename.concat dir "says" in
    let answers = match results with (p, _, true) :: _ when cross_one ~t ~dockerfile ~output:(What_it_says says) p -> fun word -> (try Util.read_file (Filename.concat says word) with Sys_error _ -> "") | _ -> Fun.const "" in
    compare_data ~home:t.home ~is_kept:((not opts.check_only) && List.for_all (fun (_, _, ok) -> ok) results) (answers "collections");
    Printf.printf "\n";
    List.iter
      (fun (p, out, ok) ->
        let where = match out with Cross.To_image tag -> "image " ^ tag | Cross.To_dir d | Cross.What_it_says d -> Filename.concat d t.Target.name in
        Printf.printf "  %s  %s → %s\n" (if ok then "\xe2\x9c\x93" else "\xe2\x9c\x97") (Cross.docker_platform p) where)
      results;
    let failed = List.filter (fun (_, _, ok) -> not ok) results in
    if failed = [] then (Printf.printf "\n  what it reads from its environment:\n\n%s" (answers "settings"); 0)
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
