(* Discover inline test libraries from Dune before the watch takes its build
   lock. Build runners alongside the server and run changed binaries on settle.
   Older Dune versions fall back to runners present in the build tree. *)

type runner = {
  lib : string;
  exe : string;
  target : string;
}

type t = {
  root : string;
  watch_roots : string list;
  patience : float;  (* seconds that a suite may take *)
  mutable runners : runner list option;  (* None = not yet discovered *)
  mtimes : (string, float) Hashtbl.t;  (* per runner TARGET: the newest mtime of what it ran from, to its end *)
  mutable running : (string * float) option;  (* the suite that runs now, and since when *)
  (* warm-path state (all optional; absence ⇒ the cold path is used, unchanged) *)
  mutable worker : Test_worker.t option;       (* set by the supervisor after it spawns the worker *)
  mutable describe : string option;            (* cached `dune describe workspace`; refreshed on a load miss *)
  mutable stanzas : (string * float) list;     (* the app's dune files when it was read, and when each was written *)
  chains : (string, (Test_chain.t, string) Stdlib.result) Hashtbl.t;  (* per-target derived chain (or why not) *)
}

(* ═══════════════════════════════════════════════════════════════════════════ *)
(*  Discovery                                                                *)
(* ═══════════════════════════════════════════════════════════════════════════ *)

let ends_with suffix s =
  let ls = String.length s and lsuf = String.length suffix in
  ls >= lsuf && String.sub s (ls - lsuf) lsuf = suffix

let starts_with s prefix =
  let lp = String.length prefix in
  String.length s >= lp && String.sub s 0 lp = prefix

let uniq xs =
  let rec go seen = function
    | [] -> List.rev seen
    | x :: xs -> if List.mem x seen then go seen xs else go (x :: seen) xs
  in
  go [] xs

let normalize_rel path =
  let path = String.trim path in
  if starts_with path "./" then String.sub path 2 (String.length path - 2) else path

(* the build CONTEXT dir for a workspace-relative path — [<root>/_build/default] on the [dev] profile
   (unchanged), or the isolated [<root>/_build/<profile>/default] otherwise. See {!Build_dir}. *)
let build_dir root rel = Filename.concat (Build_dir.context_dir ~root) rel

(* recursively find .<lib>.inline-tests dirs under the build context dir *)
let rec find_dirs acc dir depth =
  if depth > 6 then acc (* don't recurse too deep *)
  else
    let entries = try Sys.readdir dir with _ -> [||] in
    Array.fold_left (fun acc entry ->
      let path = Filename.concat dir entry in
      if ends_with ".inline-tests" entry && entry.[0] = '.' && Sys.is_directory path then begin
        let inner = String.sub entry 1 (String.length entry - 1 - String.length ".inline-tests") in
        let exe_path = Filename.concat path "inline-test-runner.exe" in
        if Sys.file_exists exe_path then begin
          (* target is workspace-relative: strip the root/_build/default/ prefix *)
          let prefix = Filename.concat (Filename.concat "" "_build") "default" in
          let full_prefix = Filename.concat "" prefix in
          let target =
            let lp = String.length full_prefix in
            let le = String.length exe_path in
            if le > lp + 1 && String.sub exe_path 0 lp = full_prefix then
              String.sub exe_path (lp + 1) (le - lp - 1)
            else exe_path
          in
          { lib = inner; exe = exe_path; target } :: acc
        end else acc
      end
      else if Sys.is_directory path && entry.[0] <> '.' then find_dirs acc path (depth + 1)
      else acc)
      acc entries

let rec source_dirs acc dir depth =
  if depth > 8 then acc
  else
    let entries = try Sys.readdir dir with _ -> [||] in
    let acc =
      if Array.exists (( = ) "dune") entries then dir :: acc else acc
    in
    Array.fold_left
      (fun acc entry ->
        let path = Filename.concat dir entry in
        (* dune looks into none of the first two either, and into the third only for nothing *)
        if entry.[0] <> '_' && entry.[0] <> '.' && entry <> "node_modules" && (try Sys.is_directory path with Sys_error _ -> false) then
          source_dirs acc path (depth + 1)
        else acc)
      acc entries

let find_balanced_after s open_pos =
  let rec go depth i =
    if i >= String.length s then None
    else
      match s.[i] with
      | '(' -> go (depth + 1) (i + 1)
      | ')' ->
        let depth = depth - 1 in
        if depth = 0 then Some i else go depth (i + 1)
      | _ -> go depth (i + 1)
  in
  go 0 open_pos

let test_names_from_dune text =
  let rec find_from acc i =
    match Dune_watch.find_sub (String.sub text i (String.length text - i)) "(test" with
    | None -> List.rev acc
    | Some rel ->
      let open_pos = i + rel in
      let next = open_pos + 5 in
      let stop = find_balanced_after text open_pos in
      let stanza =
        match stop with
        | None -> String.sub text open_pos (String.length text - open_pos)
        | Some j -> String.sub text open_pos (j - open_pos + 1)
      in
      let name =
        match Dune_watch.find_sub stanza "(name" with
        | None -> None
        | Some p ->
          let i = ref (p + 5) in
          while !i < String.length stanza && (stanza.[!i] = ' ' || stanza.[!i] = '\n' || stanza.[!i] = '\t') do incr i done;
          let j = ref !i in
          while
            !j < String.length stanza
            && stanza.[!j] <> ' ' && stanza.[!j] <> '\n' && stanza.[!j] <> '\t' && stanza.[!j] <> ')'
          do
            incr j
          done;
          if !j > !i then Some (String.sub stanza !i (!j - !i)) else None
      in
      find_from (match name with Some n -> n :: acc | None -> acc) (match stop with Some j -> j + 1 | None -> next)
  in
  find_from [] 0

let rel_of_abs ~root path =
  let prefix = root ^ "/" in
  if starts_with path prefix then String.sub path (String.length prefix) (String.length path - String.length prefix)
  else path

let conventional_unit_test_runners ~root source_root =
  source_dirs [] source_root 0
  |> List.filter (fun dir -> ends_with "_test" (Filename.basename dir))
  |> List.concat_map (fun dir ->
       let dune = Filename.concat dir "dune" in
       let text = try In_channel.with_open_text dune In_channel.input_all with _ -> "" in
       let rel_dir = rel_of_abs ~root dir |> normalize_rel in
       test_names_from_dune text
       |> List.map (fun name ->
            let exe = Filename.concat (build_dir root rel_dir) (name ^ ".exe") in
            { lib = Filename.basename dir; exe; target = Filename.concat rel_dir (name ^ ".exe") }))

let discover ?inline root watch_roots =
  let build_default = Build_dir.context_dir ~root in
  let prefix = build_default ^ "/" in
  let lp = String.length prefix in
  let build_roots =
    match watch_roots with
    | [] -> [ build_default ]
    | xs -> List.map (build_dir root) xs
  in
  let built_inline () =
    List.fold_left (fun acc dir -> find_dirs acc dir 0) [] build_roots
  |> List.map (fun r ->
    (* the target dune needs is workspace-relative (no _build/default/ prefix) *)
    let target =
      let le = String.length r.exe in
      if le > lp && String.sub r.exe 0 lp = prefix then String.sub r.exe lp (le - lp)
      else r.target
    in
    { r with target })
  in
  let inline = match (match inline with Some known -> known | None -> Discover.inline_tests ~root) with
    | None -> built_inline ()
    | Some libraries -> List.filter_map (fun (dir, lib) ->
        if (watch_roots <> [] && not (List.exists (fun scope ->
             dir = scope || starts_with dir (scope ^ "/")) watch_roots)) then None
        else
          let target = Filename.concat dir ("." ^ lib ^ ".inline-tests/inline-test-runner.exe") |> normalize_rel in
          Some {lib; target; exe = Filename.concat build_default target}) libraries
  in
  let conventional =
    watch_roots
    |> List.concat_map (fun rel -> conventional_unit_test_runners ~root (Filename.concat root rel))
  in
  inline @ conventional |> List.sort_uniq (fun a b -> compare a.target b.target)

let limit_given = Sys.getenv_opt "HUNT_LIMIT_S"

(* Hunt sees to a single test. What it cannot end, an older one or a library whose own beginning never comes to its end, is ended here,
   long after any suite on any machine is done. [HUNT_LIMIT_S] gives a test another limit, and a suite thirty times that; with 0 there
   is none *)
let patience_given () =
  match Option.bind limit_given float_of_string_opt with None -> 300. | Some s when s > 0. -> 30. *. s | Some _ -> infinity

let create ?(watch_roots = []) ?(patience = patience_given ()) ~root () =
  { root;
    watch_roots = List.map normalize_rel watch_roots |> uniq;
    patience;
    runners = None;
    mtimes = Hashtbl.create 8;
    running = None;
    worker = None;
    describe = None;
    stanzas = [];
    chains = Hashtbl.create 16 }

(* discover lazily, returning the runner list *)
let ensure t =
  match t.runners with
  | Some rs -> rs
  | None -> let rs = discover t.root t.watch_roots in t.runners <- Some rs; rs

let mtime path = try (Unix.stat path).Unix.st_mtime with _ -> 0.0

(* The warm worker loads a BYTECODE build of the test, which a native-only [(test)] stanza doesn't
   produce. The convention: a conventional test [<dir>/<name>.exe] has a byte MIRROR exe at
   [<dir>/byte/<name>.exe] (the same source compiled byte-only into a sibling dir — the byte-mirror
   convention a conventional dev-loop [(test)] follows). That keeps `@runtest`/`fennec test` running
   ONLY the native test (a byte (test) would double-run the suite + need CAML_LD_LIBRARY_PATH). A test
   WITHOUT a byte mirror simply has no warm chain ⇒ cold fallback. *)
let byte_mirror_target tg =
  (* <dir>/<name>.exe → <dir>/byte/<name>.exe *)
  let dir = Filename.dirname tg and base = Filename.basename tg in
  Filename.concat (Filename.concat dir "byte") base

(* ═══════════════════════════════════════════════════════════════════════════ *)
(*  Execution                                                                *)
(* ═══════════════════════════════════════════════════════════════════════════ *)

(* how a result was produced — for the UI/verdict + so the dev knows the warm path engaged *)
type via = Warm | Cold of string (* why it could not run warm — for the verdict, never silent *)

type result = {
  lib : string;
  passed : int;
  failed : int;
  output : string;
  ms : float;          (* wall time for this runner (cold: process; warm: fork→reap) *)
  via : via;
  dynlink_ms : float;  (* warm only: framework-.cma Dynlink time in the child (0 cold) *)
  run_ms : float;      (* warm only: the test run (test-.cmo load) time (0 cold) *)
}

type summary = { results : result list; total_passed : int; total_failed : int; ms : float }

let summary_of results =
  let sum f = List.fold_left (fun all r -> all + f r) 0 results in
  { results; total_passed = sum (fun r -> r.passed); total_failed = sum (fun r -> r.failed); ms = List.fold_left (fun all (r : result) -> all +. r.ms) 0. results }

let join earlier later =
  let ran_again (r : result) = List.exists (fun (again : result) -> again.lib = r.lib) later.results in
  summary_of (List.filter (fun r -> not (ran_again r)) earlier.results @ later.results)

type round =
  | Nothing_changed
  | Ran of summary
  | Unwanted
  | Not_loaded of runner * string
  | Worker_ended

(* parse a runner's pass/fail tally out of its captured output + exit code. Shared by the cold and
   warm paths so both report identically. (The hunt runner prints "<n> tests passed" on success and a
   failing tally otherwise; we also fall back to counting "ok" lines.) *)
let parse_tally ~code ~output =
  let lines = String.split_on_char '\n' (Dune_watch.strip_ansi output) |> List.filter (fun s -> String.trim s <> "") in
  let last = match List.rev lines with l :: _ -> String.trim l | [] -> "" in
  if code = 0 then
    match int_of_string_opt (try String.sub last 0 (String.index last ' ') with _ -> "0") with
    | Some n when n > 0 -> (n, 0)
    | _ ->
      let ok_lines =
        List.fold_left
          (fun n line ->
            let s = String.trim line in
            if String.length s >= 2 && String.sub s 0 2 = "ok" then n + 1 else n)
          0 lines
      in
      (ok_lines, 0)
  else
    let nums = String.split_on_char ' ' last |> List.filter_map int_of_string_opt in
    match nums with
    | failed :: total :: _ -> (max 0 (total - failed), failed)
    | _ -> (0, 1)

let%test "a failed Hunt run preserves the passing count" =
  parse_tally ~code:1 ~output:"  1 of 12 tests failed\n" = (11, 1)

let%test "the colours and marks of a terminal are no part of the count" =
  parse_tally ~code:0 ~output:"  \027[32m✓\027[0m  adds up \027[2m(0.1ms)\027[0m\n  \027[32m12 tests passed\027[0m in 3.1 ms\n" = (12, 0)

let is_inline (r : runner) = Filename.basename r.target = "inline-test-runner.exe"

(* What the environment of a run says. The clock of hunt's budgets is ours alone here: nobody waits for the runners of another build. And
   an inline test that does not end is told while whoever made the edit still waits for the verdict, which `fennec test` gives three
   times as long; a test in a program of its own may need longer *)
let settings r = ("HUNT_TIMING_LOCK", "off") :: (if is_inline r && limit_given = None then [ ("HUNT_LIMIT_S", "10") ] else [])

let never_ended t (r : runner) via =
  let output =
    Printf.sprintf "✗ %s has not ended after %.0f s, and was stopped. If it needs longer: HUNT_LIMIT_S=%.0f fennec dev" r.lib t.patience
      (t.patience /. 10.)
  in
  { lib = r.lib; passed = 0; failed = 1; output; ms = t.patience *. 1000.; via; dynlink_ms = 0.; run_ms = 0. }

(* run one runner the COLD way: start its native exe, capture output, parse the tally *)
let run_cold t ~unless ~why (r : runner) =
  let t0 = Unix.gettimeofday () in
  let is_over () = Unix.gettimeofday () -. t0 > t.patience and left = ref false in
  let unless () = is_over () || (left := unless (); !left) in
  let ran = Command.run ~env:(settings r) ~unless [ "/bin/sh"; "-c"; Printf.sprintf "exec %s 2>&1" (Filename.quote r.exe) ] in
  let ms = (Unix.gettimeofday () -. t0) *. 1000.0 in
  if !left then Error Unwanted
  else if (not (Command.succeeded ran)) && ms > t.patience *. 1000. then Ok (never_ended t r (Cold why))
  else
    let passed, failed = parse_tally ~code:(if Command.succeeded ran then 0 else 1) ~output:ran.out in
    Ok { lib = r.lib; passed; failed; output = ran.out; ms; via = Cold why; dynlink_ms = 0.; run_ms = 0. }

(* ═══════════════════════════════════════════════════════════════════════════ *)
(*  Warm path — what the resident worker loads for a runner                    *)
(* ═══════════════════════════════════════════════════════════════════════════ *)

(* the supervisor hands us the worker handle (and clears it when there is none). [None] ⇒ every runner takes the cold path. The chains
   derive anew: what the worker before could not load, this one may *)
let set_worker t w =
  t.worker <- w;
  Hashtbl.reset t.chains

(* test-only: inject a describe string directly (so an integrated test can exercise the full
   chain→worker→tally path without spawning `dune describe`, which would deadlock under dune runtest). *)
let set_describe_for_test t d = t.describe <- Some d; Hashtbl.reset t.chains

(* test-only: set the discovered runners directly, bypassing the filesystem scan, so an integrated
   test is hermetic about which runner runs. *)
let set_runners_for_test t rs = t.runners <- Some rs

(* read `dune describe workspace`: in its own describe dir — lock-free while the watch runs
   ({!Build_dir.describe}) — with the root auto-resolved from cwd, the same plain way Dune_watch runs
   `dune build --watch`. *)
let describe_graph () = Build_dir.describe [ "workspace" ]
let graph_of (described : Command.ended) = if Command.succeeded described && described.out <> "" then Some described.out else None
let read_describe t = graph_of (Command.run ~env:(Build_dir.describe_env ~root:t.root) (describe_graph ()))

(* the cached describe, read once *)
let fetch_describe t =
  match t.describe with
  | Some d -> Some d
  | None ->
    let d = read_describe t in
    (match d with Some _ -> t.describe <- d | None -> ());
    d

let stanzas t =
  (if t.watch_roots = [] then [ "." ] else t.watch_roots)
  |> List.concat_map (fun dir -> source_dirs [] (Filename.concat t.root dir) 0)
  |> List.map (fun dir -> let file = Filename.concat dir "dune" in (file, mtime file))

let has_new_stanzas t = stanzas t <> t.stanzas

(* re-read the describe; true when the library graph changed (the chains are then re-derived, and
   runners re-discovered — the new graph may carry a new inline-tested library) *)
let refresh t =
  t.stanzas <- stanzas t;
  match read_describe t with
  | Some d when Some d <> t.describe ->
    t.describe <- Some d;
    Hashtbl.reset t.chains;
    t.runners <- None;
    true
  | _ -> false

(* said once for each of them: a run in the cold takes a hundred times as long *)
let runs_cold t (r : runner) why =
  Printf.eprintf "[fennec dev] %s: no warm chain, tests run cold (%s)\n%!" r.lib why;
  Hashtbl.replace t.chains r.target (Error why)

(* The graph has moved (a library was added, and the chain knows nothing of it), and the chains are derived anew. Or this worker cannot
   carry the runner at all: then it runs cold from now on, and its native exe is what the watch builds for it. *)
let not_loaded t r why = if not (refresh t) then runs_cold t r why

(* Fill the describe cache and the list of runners at dev-server BOOT. dune takes a second for the two
   descriptions, so they run beside the rest of the boot; the function returned waits for them. Best-effort:
   what failed is asked again when it is needed. *)
let start_describe t =
  t.stanzas <- stanzas t;
  (* one after the other: they share a build dir *)
  let both = Command.start ~env:(Build_dir.describe_env ~root:t.root) [ describe_graph (); Discover.describe_tests ~root:t.root ] in
  fun () ->
    let described = Command.wait both in
    Option.iter (fun graph -> t.describe <- Some graph) (graph_of (List.nth described 0));
    match Discover.inline_tests_of (List.nth described 1) with
    | Some inline -> t.runners <- Some (discover ~inline:(Some inline) t.root t.watch_roots)
    | None -> ()

(* parse the direct (libraries …) of the stanza in [dune_text] that builds the exe named [exe].
   Handles (test/executable (name X) …) and (tests/executables (names … X …) …). Returns [] if the
   stanza or its libraries field isn't found (⇒ the caller can't warm-path → cold). *)
let libraries_from_dune dune_text ~exe =
  let n = String.length dune_text in
  (* split [dune_text] into top-level stanzas (balanced parens) *)
  let stanzas =
    let rec collect acc i =
      (* find the next '(' *)
      match String.index_from_opt dune_text i '(' with
      | None -> List.rev acc
      | Some open_pos -> (
        match find_balanced_after dune_text open_pos with
        | None -> List.rev acc
        | Some close_pos -> collect (String.sub dune_text open_pos (close_pos - open_pos + 1) :: acc) (close_pos + 1))
    in
    collect [] 0
  in
  ignore n;
  (* does [stanza] name [exe] via (name exe) or (names … exe …)? *)
  let names_exe stanza =
    let field_words key =
      match Dune_watch.find_sub stanza key with
      | None -> []
      | Some p ->
        (match find_balanced_after stanza p with
         | None -> []
         | Some close ->
           let inner = String.sub stanza (p + String.length key) (close - (p + String.length key)) in
           String.split_on_char ' ' (String.map (fun c -> if c = '\n' || c = '\t' || c = ')' then ' ' else c) inner)
           |> List.filter_map (fun w -> let w = String.trim w in if w = "" then None else Some w))
    in
    List.mem exe (field_words "(name") || List.mem exe (field_words "(names")
  in
  let lib_words stanza =
    match Dune_watch.find_sub stanza "(libraries" with
    | None -> []
    | Some p ->
      (match find_balanced_after stanza p with
       | None -> []
       | Some close ->
         let inner = String.sub stanza (p + String.length "(libraries") (close - (p + String.length "(libraries")) in
         String.split_on_char ' ' (String.map (fun c -> if c = '\n' || c = '\t' || c = ')' then ' ' else c) inner)
         |> List.filter_map (fun w -> let w = String.trim w in if w = "" then None else Some w))
  in
  match List.find_opt names_exe stanzas with Some s -> lib_words s | None -> []

(* derive (and cache) the runner's app-local Dynlink chain, or a string saying why we can't. *)
let chain_for t (r : runner) : (Test_chain.t, string) Stdlib.result =
  match Hashtbl.find_opt t.chains r.target with
  | Some cached -> cached
  | None ->
    let result =
      match fetch_describe t with
      | None -> Error "no dune describe"
      | Some describe ->
        if is_inline r then
          (* an (inline_tests) runner: the chain is the tested LIBRARY [r.lib] (its .cma carries the
             registrations) + its app-local deps, capped by the dune-generated runner .cmo. No dune to
             parse — the lib name comes straight off the .<lib>.inline-tests dir name. *)
          (match
             Test_chain.derive_inline ~build_prefix:(Build_dir.describe_prefix ~root:t.root) ~describe
               ~preloaded:Test_worker.preloaded ~lib:r.lib ~runner_target:r.target ()
           with
           | Ok chain -> Ok chain
           | Error e -> Error (Test_chain.error_to_string e))
        else (
          (* a conventional [(test)]: libs come from its dune's (test … (libraries …)) stanza; the test
             .cmo comes from the BYTE MIRROR (<dir>/byte/<name>.exe → its eobjs), since the native test
             has no bytecode object. The mirror's objects are what the watch builds for this runner
             ({!targets}); a miss fails the worker load → cold fallback. *)
          let dune_path = Filename.concat (Filename.concat t.root (Filename.dirname r.target)) "dune" in
          let dune_text = try In_channel.with_open_text dune_path In_channel.input_all with _ -> "" in
          match libraries_from_dune dune_text ~exe:(Filename.remove_extension (Filename.basename r.target)) with
          | [] -> Error "could not read the test's (libraries …)"
          | test_libs -> (
            match
              Test_chain.derive ~build_prefix:(Build_dir.describe_prefix ~root:t.root) ~describe
                ~preloaded:Test_worker.preloaded ~test_libs ~target:(byte_mirror_target r.target) ()
            with
            | Ok chain -> Ok chain
            | Error e -> Error (Test_chain.error_to_string e)))
    in
    (match result with Error why -> runs_cold t r why | Ok _ -> Hashtbl.replace t.chains r.target result);
    result

(* ═══════════════════════════════════════════════════════════════════════════ *)
(*  What the watch builds, and how a runner is seen to change                *)
(* ═══════════════════════════════════════════════════════════════════════════ *)

(* With a warm worker, a runner whose chain derives is built as EXACTLY the bytecode objects the worker
   loads — its local libraries' .cma's + the runner's .cmo — never its native exe: that ~30 MB link
   alone cost 0.4–0.5 s on every edit, plus a native compile of every changed module, for a binary the
   warm path never runs. A runner with no warm chain (or every runner, with no worker) keeps its native
   exe as target and probe. *)
let warm_chain t (r : runner) =
  match t.worker with None -> None | Some _ -> ( match chain_for t r with Ok chain -> Some chain | Error _ -> None)

let built t rel = if Filename.is_relative rel then build_dir t.root rel else rel

(* the policy, pure: a runner contributes its warm objects when it has them, else its native exe. Only
   WORKSPACE objects (relative paths) are build targets: a chain also loads installed (opam) archives by
   absolute path, which dune cannot build — asking it to fails the WHOLE watch build ("Don't know how to
   build …/lib/…/x.cma") and the server never starts. Those are already on disk; the worker just loads them. *)
let plan_targets (warm_objects : runner -> string list option) runners =
  runners
  |> List.concat_map (fun (r : runner) ->
         match warm_objects r with Some objs -> List.filter Filename.is_relative objs | None -> [ r.target ])
  |> uniq

let targets t = plan_targets (fun r -> Option.map Test_chain.objects (warm_chain t r)) (ensure t)

(* A runner's input stamp: it is stale when ANY object it loads changed. An implementation-only edit
   rebuilds a library .cma without touching the runner .cmo, so probing the .cmo alone would miss it;
   and the newest-of-all would miss an object that changed while still older than another. So the
   stamp combines EVERY object's mtime, and a runner reruns when its stamp differs at all. *)
let probe t (r : runner) =
  match warm_chain t r with
  | Some chain -> List.fold_left (fun acc o -> acc +. mtime (built t o)) 0.0 (Test_chain.objects chain)
  | None -> mtime r.exe

let prime t = ensure t |> List.iter (fun (r : runner) -> Hashtbl.replace t.mtimes r.target (probe t r))

(* ═══════════════════════════════════════════════════════════════════════════ *)
(*  A round: every runner whose inputs have changed                            *)
(* ═══════════════════════════════════════════════════════════════════════════ *)

let running t = t.running

(* Object paths are made absolute against the build root so the worker (whatever its cwd) resolves them. A child's exit code <> 0 is a
   test that failed, but for 75: that is the worker's word for a chain which could not be loaded (another profile, a missing library),
   and never a red test. *)
let run_warm t ~unless worker chain (r : runner) =
  let objects = List.map (built t) (Test_chain.objects chain) in
  let t0 = Unix.gettimeofday () in
  let is_over () = Unix.gettimeofday () -. t0 > t.patience in
  match Test_worker.run worker ~settings:(settings r) ~unless:(fun () -> is_over () || unless ()) ~chain:objects with
  | Error Unwanted -> if is_over () then Ok (never_ended t r Warm) else Error Unwanted
  | Error Ended -> Error Worker_ended
  | Ok { exit_code = 75; output; _ } ->
    let why = String.trim output in
    Error (Not_loaded (r, if why = "" then "the chain did not load in the warm worker" else why))
  | Ok { exit_code; output; total_ms; dynlink_ms; run_ms } ->
    let passed, failed = parse_tally ~code:exit_code ~output in
    Ok { lib = r.lib; passed; failed; output; ms = total_ms; via = Warm; dynlink_ms; run_ms }

let run_one t ~unless (r : runner) =
  t.running <- Some (r.lib, Unix.gettimeofday ());
  match t.worker with
  | None -> run_cold t ~unless ~why:"no warm worker" r
  | Some worker -> ( match chain_for t r with Ok chain -> run_warm t ~unless worker chain r | Error why -> run_cold t ~unless ~why r)

(* Only a round that has come to its end counts as run: whatever is left of another one runs again, with all that changes until then *)
let run_changed ?(unless = Command.never) t =
  let changed (r : runner) =
    let now = probe t r in
    if Hashtbl.find_opt t.mtimes r.target = Some now then None else Some (r, now)
  in
  let rec go results = function
    | [] -> if results = [] then Nothing_changed else Ran (summary_of (List.rev results))
    | (r, _) :: rest -> ( match run_one t ~unless r with Ok result -> go (result :: results) rest | Error left -> left)
  in
  let changed = List.filter_map changed (ensure t) in
  let round = Fun.protect ~finally:(fun () -> t.running <- None) (fun () -> go [] changed) in
  (match round with Ran _ -> List.iter (fun ((r : runner), now) -> Hashtbl.replace t.mtimes r.target now) changed | _ -> ());
  round

let%test "parses conventional dune test names" =
  test_names_from_dune "(test\n (name widget_test)\n (libraries fennec.fur))\n"
  = [ "widget_test" ]

let%test "discovers conventional unit test targets under watched roots [budget 1000ms: a tree of files on disk]" =
  let root = Filename.concat (Filename.get_temp_dir_name ()) ("fennec-dev-tests-" ^ string_of_int (Unix.getpid ())) in
  let app = Filename.concat root "examples/site/widget_test" in
  let rec mkdir_p dir =
    if dir = "" || dir = "." || dir = "/" || Sys.file_exists dir then ()
    else (mkdir_p (Filename.dirname dir); Unix.mkdir dir 0o755)
  in
  mkdir_p app;
  Out_channel.with_open_text (Filename.concat app "dune") (fun oc ->
      output_string oc "(test\n (name widget_test)\n (modules widget_test))\n");
  let runners = discover ~inline:(Some []) root [ "examples/site" ] in
  let ok =
    List.exists
      (fun (r : runner) ->
        r.lib = "widget_test"
        && r.target = "examples/site/widget_test/widget_test.exe"
        && Filename.basename r.exe = "widget_test.exe")
      runners
  in
  (try Sys.remove (Filename.concat app "dune") with _ -> ());
  (try Unix.rmdir app with _ -> ());
  (try Unix.rmdir (Filename.dirname app) with _ -> ());
  (try Unix.rmdir (Filename.dirname (Filename.dirname app)) with _ -> ());
  (try Unix.rmdir root with _ -> ());
  ok

let%test_unit "a dune file that is new, was written or has gone is seen, and nothing else [budget 1000ms: a tree of files on disk]" =
  let root = Filename.temp_dir "fennec-stanzas" "" in
  let file name = Filename.concat root name in
  let write name = Out_channel.with_open_bin (file name) (fun out -> output_string out "(library (name cards))") in
  List.iter (fun dir -> Sys.mkdir (file dir) 0o755) [ "app"; "app/cards"; "app/_build" ];
  write "app/dune";
  let t = create ~watch_roots:[ "app" ] ~root () in
  t.stanzas <- stanzas t;
  let seen what f = f (); let is_new = has_new_stanzas t in t.stanzas <- stanzas t; Hunt_unit.check what is_new in
  let unseen what f = f (); Hunt_unit.check what (not (has_new_stanzas t)) in
  unseen "nothing has changed" ignore;
  unseen "a module" (fun () -> write "app/cards/cards.ml");
  unseen "what dune itself has built" (fun () -> write "app/_build/dune");
  seen "a new one" (fun () -> write "app/cards/dune");
  seen "one that was written" (fun () -> Unix.utimes (file "app/dune") 1. 1.);
  seen "one that has gone" (fun () -> Sys.remove (file "app/cards/dune"));
  List.iter (fun name -> Sys.remove (file name)) [ "app/dune"; "app/cards/cards.ml"; "app/_build/dune" ];
  List.iter (fun dir -> Sys.rmdir (file dir)) [ "app/_build"; "app/cards"; "app"; "" ]

let%test "libraries_from_dune reads a (test) stanza's libraries by exe name" =
  let text =
    "(test\n (name widget_test)\n (modes byte exe)\n (modules widget_test)\n (libraries fennec.fur fennec.fur.server site_components site_store))\n\
     (executable (name other_exe) (libraries other_lib))\n"
  in
  libraries_from_dune text ~exe:"widget_test"
  = [ "fennec.fur"; "fennec.fur.server"; "site_components"; "site_store" ]

let%test "libraries_from_dune picks the RIGHT stanza when several exes share a dune" =
  let text =
    "(test (name widget_test) (libraries a b))\n(executable (name other_exe) (libraries c d))\n"
  in
  libraries_from_dune text ~exe:"other_exe" = [ "c"; "d" ]

let%test "libraries_from_dune handles a (tests (names …)) plural stanza" =
  let text = "(tests (names foo bar) (libraries x y))\n" in
  libraries_from_dune text ~exe:"bar" = [ "x"; "y" ]

let%test "libraries_from_dune returns [] for an unknown exe (⇒ cold fallback)" =
  libraries_from_dune "(test (name a) (libraries z))" ~exe:"nope" = []

let plan_runners_ =
  [ { lib = "widget_test"; exe = "/r/_build/default/x/wt/widget_test.exe"; target = "x/wt/widget_test.exe" };
    { lib = "some_lib"; exe = "/r/_build/default/x/.some_lib.inline-tests/inline-test-runner.exe";
      target = "x/.some_lib.inline-tests/inline-test-runner.exe" } ]

let%test "plan_targets: a warm runner is built as exactly its loaded objects — never its native exe" =
  let warm (r : runner) =
    if r.lib = "some_lib" then Some [ "x/some_lib.cma"; "x/.some_lib.inline-tests/.t.eobjs/byte/dune__exe__Main.cmo" ]
    else None
  in
  plan_targets warm plan_runners_
  = [ "x/wt/widget_test.exe"; "x/some_lib.cma"; "x/.some_lib.inline-tests/.t.eobjs/byte/dune__exe__Main.cmo" ]

let%test "plan_targets: an installed archive in the chain is loaded, never asked of dune" =
  plan_targets (fun _ -> Some [ "/opam/lib/fennec/pulse/fennec_pulse.cma"; "x/app.cma"; "x/own.cmo" ]) plan_runners_
  = [ "x/app.cma"; "x/own.cmo" ]

let%test "plan_targets: shared chain objects are built once" =
  plan_targets (fun _ -> Some [ "x/shared.cma"; "x/own.cmo" ]) plan_runners_ = [ "x/shared.cma"; "x/own.cmo" ]

let%test "targets with no worker: every runner keeps its native exe (the cold path, unchanged)" =
  let t = create ~watch_roots:[ "x" ] ~root:"/r" () in
  t.runners <- Some plan_runners_;
  targets t = [ "x/wt/widget_test.exe"; "x/.some_lib.inline-tests/inline-test-runner.exe" ]

let%test "byte_mirror_target puts the byte exe in a sibling byte/ dir" =
  byte_mirror_target "examples/site/widget_test/widget_test.exe"
  = "examples/site/widget_test/byte/widget_test.exe"

(* a program for a runner: a shell script, which macOS does not look at first *)
let%fixture with_suites_ ?patience scripts f =
  let dir = Filename.temp_dir "fennec-suites" "" in
  let file name = Filename.concat dir name in
  let write (name, script) = Out_channel.with_open_gen [ Open_wronly; Open_creat; Open_trunc ] 0o755 (file name) (fun out -> output_string out ("#!/bin/sh\n" ^ script)) in
  let t = create ?patience ~root:dir () in
  set_runners_for_test t (List.map (fun (name, _) -> { lib = name; exe = file name; target = name }) scripts);
  Fun.protect ~finally:(fun () -> List.iter (fun name -> Sys.remove (file name)) (Array.to_list (Sys.readdir dir)); Sys.rmdir dir) @@ fun () ->
  List.iter write scripts;
  f t ~write

let%test_unit "a round that a newer build has ended counts as not run: all of it runs with the next one [budget 10s: starts programs]" =
  with_suites_ [ ("cards", "echo 2 tests passed"); ("lists", "exec sleep 30") ] @@ fun t ~write ->
  let lists_run () = match running t with Some ("lists", _) -> true | _ -> false in
  Hunt_unit.check "it is ended" (run_changed ~unless:lists_run t = Unwanted);
  Hunt_unit.check "nothing runs" (running t = None);
  write ("lists", "echo 3 tests passed");
  (match run_changed t with
   | Ran { total_passed; results; _ } -> Hunt_unit.check_eq ~show:string_of_int "both have run" ~expected:5 ~got:total_passed; Hunt_unit.check "two suites" (List.length results = 2)
   | _ -> Hunt_unit.fail "the round did not come to its end");
  Hunt_unit.check "and then nothing has changed" (run_changed t = Nothing_changed)

let%test "a suite that does not end is told by its name [budget 10s: starts a program]" =
  with_suites_ ~patience:0.2 [ ("endless", "exec sleep 30") ] @@ fun t ~write:_ ->
  match run_changed t with
  | Ran { results = [ endless ]; total_failed = 1; _ } -> Hunt_unit.contains endless.output "✗ endless has not ended after 0 s, and was stopped"
  | _ -> false

let%test "a test says how long it may run, and whoever starts fennec dev may say another time" =
  let of_library = { lib = "cards"; exe = ""; target = "web/.cards.inline-tests/inline-test-runner.exe" } in
  List.mem ("HUNT_LIMIT_S", "10") (settings of_library) = (limit_given = None)
  && settings { of_library with target = "cards_test/cards_test.exe" } = [ ("HUNT_TIMING_LOCK", "off") ]

let%test "of two rounds, the later result of each library" =
  let ran lib passed failed = { lib; passed; failed; output = ""; ms = 1.; via = Warm; dynlink_ms = 0.; run_ms = 0. } in
  let both = join (summary_of [ ran "cards" 1 1; ran "lists" 0 3 ]) (summary_of [ ran "cards" 2 0 ]) in
  List.map (fun (r : result) -> (r.lib, r.passed, r.failed)) both.results = [ ("lists", 0, 3); ("cards", 2, 0) ]
  && both.total_passed = 2 && both.total_failed = 3 && both.ms = 2.
