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
  mutable runners : runner list option;  (* None = not yet discovered *)
  mtimes : (string, float) Hashtbl.t;  (* per runner TARGET: the newest mtime of what it runs from *)
  mutable rpc_settles : int;  (* native builds requested through the watcher, whose settles aren't edits *)
  (* warm-path state (all optional; absence ⇒ the cold path is used, unchanged) *)
  mutable worker : Test_worker.t option;       (* set by the supervisor after it spawns the worker *)
  mutable describe : string option;            (* cached `dune describe workspace`; refreshed on a load miss *)
  mutable replan : bool;  (* a refresh changed what the warm path loads: the watch must build the new objects *)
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
        if entry <> "_build" && entry <> ".git" && Sys.file_exists path && Sys.is_directory path then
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

let create ?(watch_roots = []) ~root () =
  { root;
    watch_roots = List.map normalize_rel watch_roots |> uniq;
    runners = None;
    mtimes = Hashtbl.create 8;
    rpc_settles = 0;
    worker = None;
    describe = None;
    replan = false;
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

(* run one runner the COLD way: exec its native exe, capture output, parse the tally. This is the
   always-available fallback; the warm worker path (run_via_worker) is tried first by run_changed. *)
let run_one ~why (r : runner) : result =
  let t0 = Unix.gettimeofday () in
  let tmp = Filename.temp_file "fennec-dev-test-" ".log" in
  let cmd = Printf.sprintf "%s >%s 2>&1" (Filename.quote r.exe) (Filename.quote tmp) in
  let code = Sys.command cmd in
  let ms = (Unix.gettimeofday () -. t0) *. 1000.0 in
  let output = try In_channel.with_open_bin tmp In_channel.input_all with _ -> "" in
  (try Sys.remove tmp with _ -> ());
  let passed, failed = parse_tally ~code ~output in
  { lib = r.lib; passed; failed; output; ms; via = Cold why; dynlink_ms = 0.; run_ms = 0. }

(* ═══════════════════════════════════════════════════════════════════════════ *)
(*  Warm path — try the resident worker, fall back to run_one on ANY miss       *)
(* ═══════════════════════════════════════════════════════════════════════════ *)

(* the supervisor hands us the worker handle (and clears it when the worker dies / a framework lib
   changes). [None] ⇒ every runner takes the cold path. *)
let set_worker t w =
  t.worker <- w;
  (* a fresh worker generation can change what is preloaded; the derived chains are still valid (they
     are app-local), so we keep them — only a describe/lib-structure change invalidates, below *)
  ()

(* drop the cached describe + per-target chains. Call when a dune file or the lib graph may have
   changed (the same trigger that restarts the worker), so the next warm run re-derives. *)
let invalidate_chains t =
  (* only the per-target chains reset — they re-derive from the cached describe; a describe gone stale
     (a library added since) is caught where it shows, a chain that fails to load ({!run_one_smart}) *)
  Hashtbl.reset t.chains

(* test-only: inject a describe string directly (so an integrated test can exercise the full
   chain→worker→tally path without spawning `dune describe`, which would deadlock under dune runtest). *)
let set_describe_for_test t d = t.describe <- Some d; Hashtbl.reset t.chains

(* test-only: set the discovered runners directly, bypassing the filesystem scan, so an integrated
   test is hermetic about which runner runs. *)
let set_runners_for_test t rs = t.runners <- Some rs

(* read `dune describe workspace`. Honour FENNEC_DUNE_DESCRIBE (a path to a pre-captured describe) for
   environments where plain `dune describe` can't resolve the intended root (e.g. a worktree nested
   inside another dune project) or for tests. Otherwise dune runs in its own describe dir — lock-free
   while the watch runs ({!Build_dir.describe_command}) — with the root auto-resolved from cwd, the same
   plain way Dune_watch runs `dune build --watch`. *)
let read_describe t =
  match Sys.getenv_opt "FENNEC_DUNE_DESCRIBE" with
  | Some path when path <> "" -> (try Some (In_channel.with_open_text path In_channel.input_all) with _ -> None)
  | _ -> (
    try
      let ic = Unix.open_process_in (Build_dir.describe_command ~root:t.root "workspace") in
      let s = In_channel.input_all ic in
      (match Unix.close_process_in ic with
       | Unix.WEXITED 0 when String.trim s <> "" -> Some (Build_dir.rebase_describe ~root:t.root s)
       | _ -> None)
    with _ -> None)

(* the cached describe, read once *)
let fetch_describe t =
  match t.describe with
  | Some d -> Some d
  | None ->
    let d = read_describe t in
    (match d with Some _ -> t.describe <- d | None -> ());
    d

(* re-read the describe; true when the library graph changed (the chains are then re-derived, and
   runners re-discovered — the new graph may carry a new inline-tested library) *)
let refresh_describe t =
  match read_describe t with
  | Some d when Some d <> t.describe ->
    t.describe <- Some d;
    Hashtbl.reset t.chains;
    t.runners <- None;
    true
  | _ -> false

let refresh t = if refresh_describe t then t.replan <- true

let take_replan t =
  let r = t.replan in
  t.replan <- false;
  r

(* Fill the describe cache and the list of runners at dev-server BOOT. dune takes a second for the two
   descriptions, so they run beside the rest of the boot; the function returned waits for them. Best-effort:
   what failed is asked again when it is needed. *)
let start_describe t =
  if Option.fold ~none:false ~some:(( <> ) "") (Sys.getenv_opt "FENNEC_DUNE_DESCRIBE") then fun () -> ignore (fetch_describe t)
  else begin
    let file () = Filename.temp_file "fennec-describe" ".csexp" in
    let graph = file () and tests = file () in
    let into f command = Printf.sprintf "%s > %s" command (Filename.quote f) in
    (* one after the other: they share a build dir *)
    let both = into graph (Build_dir.describe_command ~root:t.root "workspace") ^ " ; " ^ into tests (Discover.describe_tests_command ~root:t.root) in
    let pid = Unix.create_process "/bin/sh" [| "/bin/sh"; "-c"; both |] Unix.stdin Unix.stdout Unix.stderr in
    fun () ->
      (try ignore (Unix.waitpid [] pid) with Unix.Unix_error _ -> ());
      let take f = Fun.protect ~finally:(fun () -> try Sys.remove f with Sys_error _ -> ()) (fun () -> In_channel.with_open_bin f In_channel.input_all) in
      (match String.trim (take graph) with "" -> () | s -> t.describe <- Some (Build_dir.rebase_describe ~root:t.root s));
      match Discover.inline_tests_of (take tests) with
      | Some inline -> t.runners <- Some (discover ~inline:(Some inline) t.root t.watch_roots)
      | None -> ()
  end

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
        if ends_with "/inline-test-runner.exe" r.target || r.target = "inline-test-runner.exe" then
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
    (* breadcrumb: when a worker is up but a runner can't warm-path, say why ONCE (cached ⇒ once per
       target). Makes "why did my test run cold?" debuggable instead of silent. *)
    (match result with
     | Error why -> Printf.eprintf "[fennec dev] %s: no warm chain, tests run cold (%s)\n%!" r.lib why
     | Ok _ -> ());
    Hashtbl.replace t.chains r.target result;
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

(* A warm runner that fails at RUNTIME (a stale worker image, a missing object) needs its native exe,
   which the watch no longer builds. The watcher holds dune's build lock, so the one way in is to ask IT
   ([dune rpc build], blocking until built). The watcher reports that build as a settle with no edit
   behind it; [rpc_settles] tells the supervisor to drop it. *)
let build_native t (r : runner) =
  t.rpc_settles <- t.rpc_settles + 1;
  Sys.command (Printf.sprintf "dune rpc build %s >/dev/null 2>&1" (Filename.quote r.target)) = 0

let take_rpc_settles t =
  let n = t.rpc_settles in
  t.rpc_settles <- 0;
  n

(* run one runner via the warm worker, or [Error why] — the reason the caller falls back to cold and
   the verdict reports. Object paths are made absolute against the build root so the worker
   (whatever its cwd) resolves them. A worker child exit_code <> 0 is a real test FAILURE (returned,
   not a fallback). *)
let run_via_worker t (r : runner) : (result, string) Stdlib.result =
  match t.worker with
  | None -> Error "no warm worker"
  | Some w -> (
    if not (Test_worker.healthy w) then Error "warm worker unavailable"
    else
      match chain_for t r with
      | Error why -> Error why
      | Ok chain ->
        let abs rel = if Filename.is_relative rel then Filename.concat (Build_dir.context_dir ~root:t.root) rel else rel in
        let objs = List.map abs (Test_chain.objects chain) in
        (match Test_worker.run w ~chain:objs with
         | None -> Error "the warm worker did not answer"
         (* 75 = the worker's load-failed sentinel (chain couldn't Dynlink: framework CRC mismatch /
            missing dep). Fall back to the cold native exe — never surface it as a red test. *)
         | Some res when res.Test_worker.exit_code = 75 ->
           let why = String.trim res.Test_worker.output in
           Printf.eprintf "[fennec dev] %s: %s — the warm chain did not load\n%!" r.lib why;
           Error (if why = "" then "the chain did not load in the warm worker" else why)
         | Some res ->
           let passed, failed = parse_tally ~code:res.Test_worker.exit_code ~output:res.Test_worker.output in
           Ok
             { lib = r.lib;
               passed;
               failed;
               output = res.Test_worker.output;
               ms = res.Test_worker.total_ms;
               via = Warm;
               dynlink_ms = res.Test_worker.dynlink_ms;
               run_ms = res.Test_worker.run_ms }))

(* run one runner: warm if the worker can take it, else cold. NEVER fails — cold is always available,
   and ANY unexpected exception on the warm path drops to cold (the feature must never break the loop). *)
(* the warm path missed: if the library graph moved since the describe was read (a library added — its
   objects missing from the chain, "no implementation available for …"), re-derive the chain, have the
   running watch build its new objects, and try warm again — one describe (~0.4 s) instead of a cold
   run (~10 s on a real app). The watch is re-planned after this round so later edits rebuild them. *)
let rewarm t (r : runner) =
  if t.worker = None || not (refresh_describe t) then None
  else
    match chain_for t r with
    | Error _ -> None
    | Ok chain ->
      let objs = List.filter Filename.is_relative (Test_chain.objects chain) in
      t.replan <- true;
      t.rpc_settles <- t.rpc_settles + 1;
      if objs <> [] && Sys.command ("dune rpc build " ^ String.concat " " (List.map Filename.quote objs) ^ " >/dev/null 2>&1") <> 0
      then None
      else Result.to_option (try run_via_worker t r with _ -> Error "")

let run_one_smart t (r : runner) : result =
  match (try run_via_worker t r with e -> Error ("warm path raised " ^ Printexc.to_string e)) with
  | Ok res -> res
  | Error why ->
  match rewarm t r with
  | Some res -> res
  | None when warm_chain t r = None -> run_one ~why r (* the watch keeps its native exe current *)
  | None ->
    if build_native t r then run_one ~why r
    else
      { lib = r.lib; passed = 0; failed = 1; ms = 0.; via = Cold why; dynlink_ms = 0.; run_ms = 0.;
        output = "the warm worker could not run this suite (" ^ why ^ ") and its native test runner failed to build" }

(* a runner the plan has never seen — the inline tests of a library that joined the graph after boot
   (boot primes every runner it found). It runs at once: the verdict of the edit that linked the
   library already carries its tests. Its objects are built through the watch first (they are not in
   the watch's plan yet); the watch is re-planned after the round. *)
let run_newcomer t (r : runner) =
  (match chain_for t r with
   | Ok chain ->
     let objs = List.filter Filename.is_relative (Test_chain.objects chain) in
     if objs <> [] then begin
       t.rpc_settles <- t.rpc_settles + 1;
       t.replan <- true;
       ignore (Sys.command ("dune rpc build " ^ String.concat " " (List.map Filename.quote objs) ^ " >/dev/null 2>&1"))
     end
   | Error _ -> ());
  let res = run_one_smart t r in
  Hashtbl.replace t.mtimes r.target (probe t r);
  res

let run_changed t =
  let newcomers () = List.filter (fun (r : runner) -> not (Hashtbl.mem t.mtimes r.target)) (ensure t) in
  let before = newcomers () in
  let changed = List.filter (fun (r : runner) ->
    not (List.memq r before)
    && begin
      let cur = probe t r in
      let prev = try Hashtbl.find t.mtimes r.target with Not_found -> 0.0 in
      Hashtbl.replace t.mtimes r.target cur;
      cur <> prev
    end
  ) (ensure t) in
  let t0 = Unix.gettimeofday () in
  let results = List.map (run_one_smart t) changed in
  (* the round may itself re-read the graph (a chain that failed to load, {!rewarm}): its newcomers too *)
  let results = results @ List.map (run_newcomer t) before in
  let results = results @ List.map (run_newcomer t) (newcomers ()) in
  if results = [] then None
  else begin
    let ms = (Unix.gettimeofday () -. t0) *. 1000.0 in
    let total_passed = List.fold_left (fun a r -> a + r.passed) 0 results in
    let total_failed = List.fold_left (fun a r -> a + r.failed) 0 results in
    Some { results; total_passed; total_failed; ms }
  end

let%test "parses conventional dune test names" =
  test_names_from_dune "(test\n (name widget_test)\n (libraries fennec.fur))\n"
  = [ "widget_test" ]

let%test "discovers conventional unit test targets under watched roots [budget 250ms: builds and walks a temp tree on disk]" =
  let root = Filename.concat (Filename.get_temp_dir_name ()) ("fennec-dev-tests-" ^ string_of_int (Unix.getpid ())) in
  let app = Filename.concat root "examples/site/widget_test" in
  let rec mkdir_p dir =
    if dir = "" || dir = "." || dir = "/" || Sys.file_exists dir then ()
    else (mkdir_p (Filename.dirname dir); Unix.mkdir dir 0o755)
  in
  mkdir_p app;
  Out_channel.with_open_text (Filename.concat app "dune") (fun oc ->
      output_string oc "(test\n (name widget_test)\n (modules widget_test))\n");
  let runners = discover root [ "examples/site" ] in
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

let%test "take_rpc_settles hands over the count of watcher builds that weren't edits, once" =
  let t = create ~root:"/r" () in
  t.rpc_settles <- 2;
  take_rpc_settles t = 2 && take_rpc_settles t = 0

let%test "byte_mirror_target puts the byte exe in a sibling byte/ dir" =
  byte_mirror_target "examples/site/widget_test/widget_test.exe"
  = "examples/site/widget_test/byte/widget_test.exe"
