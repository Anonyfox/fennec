(* The PRIMARY proof for the warm test worker — a direct drive of the worker over its socket, with NO
   dev server in the loop (that's what makes it reliable: a measurement loop against the live dev
   server would race the watcher; a direct drive does not).

   It proves, end to end:
     A. the example's component inline-test chain runs the app's component tests via the worker — scoped
        to examples/site/ (no preloaded framework tests leak in) — at low single/double-digit ms (vs the
        ~320-450ms cold relink+launch baseline);
     B. a CROSS-FILE chain works (a dep .cma Dynlinked before the leaf module that uses it);
     C. CHANGED-MODULE reload across two requests to ONE worker — load Widget v1, then Widget v2 (same
        module name) — with no "already loaded" conflict, because each run forks;
     D. a worker that was killed, or that ends at its start, is told to the caller, who starts another or
        goes the cold way;
     I. a run that never ends is ended once nobody wants it, and the next one is served at once;
     K. nothing of a run stays behind when the worker is ended, and a program that a run leaves behind
        keeps nobody waiting.

   Artifacts are forced to exist by the rule's (deps …). dune runs this rule's action inside the build
   tree (cwd = …/_build/default/cli/test), so we anchor on the BUILD ROOT — the ancestor dir that
   actually contains cli/dev/worker — by walking up from cwd. (Walking to dune-project is wrong here:
   dune copies a dune-project into _build/default, so that walk stops one level too shallow.) *)

let build_root () =
  let anchor = "cli/dev/worker/fennec_test_worker.bc" in
  let rec up d =
    if Sys.file_exists (Filename.concat d anchor) then Some d
    else
      let p = Filename.dirname d in
      if p = d then None else up p
  in
  (* try the cwd-anchored build tree first; fall back to <dune-project root>/_build/default *)
  match up (Sys.getcwd ()) with
  | Some d -> d
  | None ->
    let rec proj d =
      if Sys.file_exists (Filename.concat d "dune-project") then d
      else let p = Filename.dirname d in if p = d then Sys.getcwd () else proj p
    in
    Filename.concat (proj (Sys.getcwd ())) "_build/default"

let bd = build_root ()
let bp rel = Filename.concat bd rel

let failures = ref 0
let check name ok = Printf.printf "%s %s\n%!" (if ok then "ok  " else "FAIL") name; if not ok then incr failures

let str_contains hay needle =
  let nh = String.length hay and nn = String.length needle in
  let rec go i = if i + nn > nh then false else if String.sub hay i nn = needle then true else go (i + 1) in
  nn = 0 || go 0

(* Count the component source locations, independent of the reporter's glyphs and colors. *)
let component_checks output =
  String.split_on_char '\n' output
  |> List.filter (fun line -> str_contains line "(examples/site/web/components/")
  |> List.length

(* ── the example's COMPONENT inline-test chain: the app-local lib .cma's (dependency order) then the
   dune-generated inline-test-runner .cmo. Loading site_components.cma REGISTERS its inline let%test;
   loading the runner .cmo runs them (the runner passes its library — site_components — so the
   framework tests the worker preloaded are filtered out: the run is purely the component lib's). ── *)
let example_chain =
  [ bp "examples/site/web/store/site_store.cma";
    bp "examples/site/_client/styles/site_styles.cma";
    bp "examples/site/web/methods/site_methods.cma";
    bp "examples/site/web/components/site_components.cma";
    bp "examples/site/web/components/.site_components.inline-tests/.t.eobjs/byte/dune__exe__Main.cmo" ]

let () =
  (* This drive test runs against the real `dune runtest` build in `_build/default`; {!Build_dir}
     resolves there by default (only `fennec dev` opts into `fastdev`), so nothing to set here. *)
  (* The worker dlopens the project C stubs (dllpaw_stubs, …) via CAML_LD_LIBRARY_PATH. Stublibs walks
     up from cwd to dune-project, but here cwd is inside the build tree (a dune-project is copied into
     _build/default), so we add the dll dirs explicitly from the build root [bd] we already resolved
     (plus the opam stublibs, which Stublibs handles). *)
  let add_stub_dir d =
    let cur = try Sys.getenv "CAML_LD_LIBRARY_PATH" with Not_found -> "" in
    if Sys.file_exists d && not (List.mem d (String.split_on_char ':' cur)) then
      Unix.putenv "CAML_LD_LIBRARY_PATH" (if cur = "" then d else d ^ ":" ^ cur)
  in
  List.iter (fun rel -> add_stub_dir (bp rel)) [ "paw"; "mongo/ffi"; "mongo/burrow/lmdb" ];
  Fennec_dev.Stublibs.ensure ();  (* adds the opam switch's stublibs *)
  (* resolve the worker binary deterministically *)
  (* the checks below count per-test lines, which the runner lists only in verbose mode *)
  Unix.putenv "HUNT_VERBOSE" "1";
  (* a copy that may not be started by itself: only through its interpreter, which is what keeps macOS from looking at it *)
  let worker_file = Filename.temp_file "fennec-worker" ".bc" in
  at_exit (fun () -> Sys.remove worker_file);
  In_channel.with_open_bin (bp "cli/dev/worker/fennec_test_worker.bc") (fun built ->
      Out_channel.with_open_bin worker_file (fun copy -> Out_channel.output_string copy (In_channel.input_all built)));
  Unix.putenv "FENNEC_TEST_WORKER" worker_file;

  let started = Unix.gettimeofday () in
  (match Fennec_dev.Test_worker.spawn ~root:bd () with
   | None -> check "there is a worker" false
   | Some w ->
     check (Printf.sprintf "nobody waits for a worker that begins (%.0f ms)" ((Unix.gettimeofday () -. started) *. 1000.))
       (not (Fennec_dev.Test_worker.has_answered w));

     (* ── A. the example component inline tests, warm ───────────────────────────────────────── *)
     (match Fennec_dev.Test_worker.run w ~chain:example_chain with
      | Error _ -> check "A: example component tests run via worker" false
      | Ok r ->
        check "A: and it has answered" (Fennec_dev.Test_worker.has_answered w);
        check "A: example exit code 0" (r.exit_code = 0);
        if r.exit_code <> 0 then Printf.printf "    exit %d, saying:\n%s\n%!" r.exit_code r.output;
        check "A: ran the inline component tests (>= 10)" (component_checks r.output >= 10);
        (* the backend scopes the run to examples/site/, so the framework tests the worker preloaded
           (with -linkall) must NOT appear — no test line carries a fennec/ source path *)
        check "A: the run is SCOPED to the app (no framework tests leaked in)" (not (str_contains r.output "fennec/"));
        check "A: example output is clean (no timing sentinel leak)" (not (str_contains r.output "FENNEC_TW_TIMING"));
        Printf.printf "    [measured] example: total=%.1fms dynlink=%.1fms run=%.1fms (%d component checks)\n%!"
          r.total_ms r.dynlink_ms r.run_ms (component_checks r.output));

     (* the SAME chain again in the same worker (warm-warm) must also be green + scoped *)
     (match Fennec_dev.Test_worker.run w ~chain:example_chain with
      | Ok r -> check "A2: example re-run in same worker still green + scoped"
          (r.exit_code = 0 && component_checks r.output >= 10 && not (str_contains r.output "fennec/"))
      | Error _ -> check "A2: example re-run in same worker still green + scoped" false);

     (* ── B. cross-file chain (dep .cma before the leaf that references it) ──────────────────── *)
     let chain_v1 =
       [ bp "cli/test/wwfix/dep/wwfix_dep.cma"; bp "cli/test/wwfix/v1/.wwfix_v1.objs/byte/widget.cmo" ]
     in
     (match Fennec_dev.Test_worker.run w ~chain:chain_v1 with
      | Error _ -> check "B: cross-file chain runs" false
      | Ok r ->
        check "B: cross-file chain exit 0" (r.exit_code = 0);
        check "B: leaf saw the dep's marker (dep loaded first)" (str_contains r.output "WW:marker");
        check "B: ran v1" (str_contains r.output "v1"));

     (* ── C. changed-module reload: Widget v1 then Widget v2 in the SAME worker ──────────────── *)
     let chain_v2 =
       [ bp "cli/test/wwfix/dep/wwfix_dep.cma"; bp "cli/test/wwfix/v2/.wwfix_v2.objs/byte/widget.cmo" ]
     in
     (match Fennec_dev.Test_worker.run w ~chain:chain_v2 with
      | Error _ -> check "C: reload v2 runs" false
      | Ok r ->
        check "C: reload v2 exit 0 (no module-already-loaded conflict)" (r.exit_code = 0);
        check "C: v2 body actually ran (fresh bytes, not the cached v1)" (str_contains r.output "v2"));

     (* ── F. an INSTALLED archive the worker does not link (str) is dynlinked from its install dir ──
        The chain derivation now loads any library the worker lacks; this proves the worker side for
        real: the leaf can only print if str.cma loaded first. G: an archive the image ALREADY links
        (unix) in the chain is satisfied, not a load failure. *)
     (match (Sys.getenv_opt "WWFIX_STR_CMA", Sys.getenv_opt "WWFIX_UNIX_CMA") with
      | Some str_cma, Some unix_cma ->
        let leaf = bp "cli/test/wwfix/ext/.wwfix_ext.objs/byte/ext_widget.cmo" in
        (match Fennec_dev.Test_worker.run w ~chain:[ str_cma; leaf ] with
         | Error _ -> check "F: an installed archive the worker lacks loads" false
         | Ok r ->
           check "F: an installed archive the worker lacks loads (exit 0)" (r.exit_code = 0);
           check "F: the leaf used it (Str ran in the worker)" (str_contains r.output "bonono"));
        (match Fennec_dev.Test_worker.run w ~chain:[ unix_cma; str_cma; leaf ] with
         | Error _ -> check "G: an already-linked archive is satisfied" false
         | Ok r -> check "G: an already-linked archive is satisfied (exit 0, leaf ran)" (r.exit_code = 0 && str_contains r.output "bonono"))
      | _ -> check "F/G: dune passed the str/unix install paths (WWFIX_STR_CMA, WWFIX_UNIX_CMA)" false);

     (* ── E. INTEGRATED dev-loop edit: Dev_tests.run_changed through the worker ──────────────────
        The end-to-end path the supervisor uses: an edit rebuilds the tested library's .cma (the watch
        builds a warm runner's bytecode objects, never its native exe) → run_changed sees the newest
        chain object advance → derives the chain (for an (inline_tests) runner: the tested lib + its
        app-local deps + the generated runner .cmo, via Test_chain.derive_inline) → runs it via the
        worker → parses the tally. We inject a hand-built describe (mirroring the real example graph;
        spawning `dune describe` here would deadlock under dune runtest) and simulate an implementation-
        only edit by bumping the library .cma's mtime (the runner .cmo and the native exe are untouched).
        Asserts a WARM, scoped summary of the component tests — and that the native exe is never the
        trigger for a warm runner. *)
     (* the SOURCE project root (parent of _build/default): run_via_worker re-roots the .cma/.cmo under
        <src_root>/_build/default. *)
     let src_root = Filename.dirname (Filename.dirname bd) in
     (* site_components requires site_store + site_styles + site_methods + fennec.fur.server (its real deps) *)
     let library name dir requires =
       let open Fennec_dev.Csexp in
       let is field value = List [ Atom field; value ] in
       List
         [ Atom "library";
           List
             [ is "name" (Atom name); is "uid" (Atom name); is "local" (Atom "true");
               is "requires" (List (List.map (fun name -> Atom name) requires));
               is "source_dir" (Atom (Fennec_dev.Build_dir.describe_prefix ~root:src_root ^ dir)) ] ]
     in
     let describe =
       Fennec_dev.Csexp.to_string
         (List
            [ library "site_styles" "examples/site/_client/styles" [];
              library "site_store" "examples/site/web/store" [ "fennec.fur" ];
              library "site_methods" "examples/site/web/methods" [ "site_store"; "fennec.fur" ];
              library "site_components" "examples/site/web/components"
                [ "site_store"; "site_styles"; "site_methods"; "fennec.fur.server"; "fennec.fur" ];
              library "fennec.fur" "fennec/fur" [];
              library "fennec.fur.server" "fennec/fur/server" [ "fennec.fur" ];
              library "fennec.pulse.sift" "fennec/pulse/sift" [] ])
     in
     let watch_roots = [ "examples/site" ] in
     let dt = Fennec_dev.Dev_tests.create ~watch_roots ~root:src_root () in
     Fennec_dev.Dev_tests.set_worker dt (Some w);
     Fennec_dev.Dev_tests.set_describe_for_test dt describe;
     (* register exactly the real site_components inline-test runner (skip filesystem discovery so the
        test is hermetic), prime its inputs as "seen", then bump the tested library's .cma — exactly what
        an implementation-only edit rebuilds *)
     let runner_target = "examples/site/web/components/.site_components.inline-tests/inline-test-runner.exe" in
     let exe_abs = bp runner_target in
     Fennec_dev.Dev_tests.set_runners_for_test dt
       [ { Fennec_dev.Dev_tests.lib = "site_components"; exe = exe_abs; target = runner_target } ];
     Fennec_dev.Dev_tests.prime dt;
     let bump path = let st = Unix.stat path in Unix.utimes path st.Unix.st_atime (st.Unix.st_mtime +. 5.0) in
     (* the converse first: touching ONLY the native exe is no reason to re-run a warm runner *)
     bump exe_abs;
     check "E: a warm runner ignores its native exe (never built in the warm loop)"
       (Fennec_dev.Dev_tests.run_changed dt = Nothing_changed);
     bump (bp "examples/site/web/components/site_components.cma");
     (match Fennec_dev.Dev_tests.run_changed dt with
      | Nothing_changed | Unwanted | Not_loaded _ | Worker_ended -> check "E: integrated run_changed produced a result" false
      | Ran s ->
        check "E: integrated run is green + scoped (>= 10 passed, 0 failed)"
          (s.Fennec_dev.Dev_tests.total_passed >= 10 && s.Fennec_dev.Dev_tests.total_failed = 0);
        let warm = List.for_all (fun (r : Fennec_dev.Dev_tests.result) -> r.Fennec_dev.Dev_tests.via = Fennec_dev.Dev_tests.Warm) s.Fennec_dev.Dev_tests.results in
        check "E: integrated path took the WARM worker (not cold fallback)" warm;
        (match s.Fennec_dev.Dev_tests.results with
         | r :: _ ->
           check "E: inline runner exit preserves both timing intervals" (r.dynlink_ms > 0. && r.run_ms > 0.);
           Printf.printf "    [measured] integrated run_changed: via=%s total=%.1fms dynlink=%.1fms run=%.1fms\n%!"
             (match r.Fennec_dev.Dev_tests.via with Fennec_dev.Dev_tests.Warm -> "warm" | Cold why -> "cold: " ^ why)
             r.Fennec_dev.Dev_tests.ms r.Fennec_dev.Dev_tests.dynlink_ms r.Fennec_dev.Dev_tests.run_ms
         | [] -> ()));

     (* ── I, K. runs that do not end, or leave something behind ──────────────────────────────── *)
     let endless = [ bp "cli/test/wwfix/endless/.wwfix_endless.objs/byte/endless.cmo" ] in
     let pid_file = Filename.temp_file "wwfix" ".pid" in
     at_exit (fun () -> Sys.remove pid_file);
     let who () = int_of_string_opt (In_channel.with_open_bin pid_file In_channel.input_all) in
     let lives pid = match Unix.kill pid 0 with () -> true | exception Unix.Unix_error _ -> false in
     let settings = [ ("WWFIX_PID", pid_file) ] in
     (* nobody wants it any more as soon as it runs *)
     let runs = ref None in
     let once_it_runs f () = runs := who (); if !runs <> None then f (); !runs <> None in
     let left = Fennec_dev.Test_worker.run w ~settings ~unless:(once_it_runs ignore) ~chain:endless in
     check "I: a run that never ends is left" (left = Error Unwanted);
     (match Fennec_dev.Test_worker.run w ~chain:example_chain with
      | Ok r -> check "I: the next one is served, by the same worker" (r.exit_code = 0)
      | Error _ -> check "I: the next one is served, by the same worker" false);
     check "I: and nothing is left of the one before" (match !runs with Some pid -> not (lives pid) | None -> false);
     Out_channel.with_open_bin pid_file ignore;
     (match Fennec_dev.Test_worker.run w ~settings:(("WWFIX_LEAVES", "a program") :: settings) ~chain:endless with
      | Ok r ->
        let pid = Option.get (who ()) in
        check "K: a program that a run leaves behind keeps nobody waiting" (r.exit_code = 0 && str_contains r.output "begun" && lives pid);
        Unix.kill pid Sys.sigkill
      | Error _ -> check "K: a program that a run leaves behind keeps nobody waiting" false);

     (* ── D. a worker that has gone ──────────────────────────────────────────────────────────── *)
     Unix.kill (Fennec_dev.Test_worker.pid w) Sys.sigkill;
     check "D: a worker that was killed is told, not waited for" (Fennec_dev.Test_worker.run w ~chain:example_chain = Error Ended);
     check "D: it had been of use" (Fennec_dev.Test_worker.has_answered w);
     Fennec_dev.Test_worker.shutdown w;
     let broken = Filename.temp_file "fennec-worker" ".sh" in
     at_exit (fun () -> Sys.remove broken);
     Out_channel.with_open_bin broken (fun file -> output_string file "#!/bin/sh\nexit 3\n");
     Unix.chmod broken 0o755;
     Unix.putenv "FENNEC_TEST_WORKER" broken;
     let w = Option.get (Fennec_dev.Test_worker.spawn ~root:bd ()) in
     check "D: one that ends at its start, too" (Fennec_dev.Test_worker.run w ~chain:example_chain = Error Ended);
     check "D: and that has been of no use" (not (Fennec_dev.Test_worker.has_answered w));
     Unix.putenv "FENNEC_TEST_WORKER" worker_file;
     Out_channel.with_open_bin pid_file ignore;
     let w = Option.get (Fennec_dev.Test_worker.spawn ~root:bd ()) in
     ignore (Fennec_dev.Test_worker.run w ~settings ~unless:(once_it_runs (fun () -> Fennec_dev.Test_worker.shutdown w)) ~chain:endless);
     check "K: the worker ends, and takes the run with it" (match !runs with Some pid -> not (lives pid) | None -> false);

     (* ── H. what stays warm is worth it: a run takes a fraction of a worker's start ──────────
        In processor time, which the machine's other work adds nothing to; the clock counts all of it. *)
     let taken () = let t = Unix.times () in (t.tms_cutime +. t.tms_cstime) *. 1000. in
     let worker_that_runs times =
       let before = taken () in
       Option.iter (fun w ->
           for _ = 1 to times do ignore (Fennec_dev.Test_worker.run w ~chain:example_chain) done;
           Fennec_dev.Test_worker.shutdown w)
         (Fennec_dev.Test_worker.spawn ~root:bd ());
       taken () -. before
     in
     let once = worker_that_runs 1 in
     let run = (worker_that_runs 6 -. once) /. 5. in
     let start = once -. run in
     check (Printf.sprintf "H: a run (%.1f ms of processor time) takes less than half of a worker's start (%.1f ms)" run start)
       (0. < run && run < start /. 2.));

  if !failures = 0 then (Printf.printf "all warm-worker drive checks passed.\n%!"; exit 0)
  else (Printf.printf "%d warm-worker drive checks FAILED.\n%!" !failures; exit 1)
