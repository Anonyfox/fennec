(* Inline unit tests — the third hunt layer.

   Mirrors Http's output style (same caps/color/glyph, same check-per-line format) so the
   three layers look and feel like one tool. The registry is a global mutable list; tests
   register as module-init side effects and run in registration order (reversed at run-time
   since prepend is O(1)). Thread-safety is not required — one runner per library, sequential. *)

(* ═══════════════════════════════════════════════════════════════════════════════════════ *)
(*  Capabilities (self-contained — no dep on the main hunt library)                       *)
(* ═══════════════════════════════════════════════════════════════════════════════════════ *)

let getenv k = match Sys.getenv_opt k with Some "" | None -> None | s -> s

(* System needs come from this library's own stubs, never [Unix]/[Filename]: the runtime is linked
   into browser bundles (fur's core keeps inline tests), where those modules' initialisation would be
   paid by every bundle (see fennec_runnable_stubs.c). *)
external now_ns : unit -> int = "fennec_hunt_now_ns" [@@noalloc]
external cpu_ns : unit -> int = "fennec_hunt_cpu_ns" [@@noalloc]
external isatty_stdout : unit -> bool = "fennec_hunt_isatty_stdout"
external setenv : string -> string -> unit = "fennec_hunt_setenv"
external lock_open : string -> int = "fennec_hunt_lock_open"
external lock_close : int -> unit = "fennec_hunt_lock_close"
external lock : int -> int -> int -> unit = "fennec_hunt_lock"

let basename p = match String.rindex_opt p '/' with Some i -> String.sub p (i + 1) (String.length p - i - 1) | None -> p
let dirname p = match String.rindex_opt p '/' with Some 0 -> "/" | Some i -> String.sub p 0 i | None -> "."
let truthy = function Some v -> v <> "0" && String.lowercase_ascii v <> "false" | None -> false

type caps = { color : bool; unicode : bool }

let detect_caps () : caps =
  let isatty = isatty_stdout () in
  let term = Option.value ~default:"" (getenv "TERM") in
  let dumb = term = "dumb" in
  let color =
    if getenv "NO_COLOR" <> None then false
    else if truthy (getenv "FORCE_COLOR") || truthy (getenv "CLICOLOR_FORCE") then true
    else isatty && not dumb && term <> ""
  in
  let lc = Option.value ~default:"" (getenv "LC_ALL") ^ Option.value ~default:"" (getenv "LC_CTYPE") ^ Option.value ~default:"" (getenv "LANG") in
  let has_sub hay needle = let hl = String.length hay and nl = String.length needle in
    let rec go i = i + nl <= hl && (String.sub hay i nl = needle || go (i + 1)) in nl = 0 || go 0 in
  let unicode = (not dumb) && (not (truthy (getenv "FENNEC_HUNT_ASCII"))) && has_sub (String.lowercase_ascii lc) "utf" in
  { color; unicode }

let caps = lazy (detect_caps ())
let color code s = if (Lazy.force caps).color then "\027[" ^ code ^ "m" ^ s ^ "\027[0m" else s
let glyph uni ascii = if (Lazy.force caps).unicode then uni else ascii

(* ═══════════════════════════════════════════════════════════════════════════════════════ *)
(*  Registration                                                                          *)
(* ═══════════════════════════════════════════════════════════════════════════════════════ *)

type entry = {
  library : string;
  name : string;
  file : string;  (* "" when registered without location *)
  line : int;     (* 0 when unknown *)
  body : unit -> unit;  (* raises on failure *)
}

let registered : entry list ref = ref []

let add e = registered := e :: !registered

let test name body =
  add { library = ""; name; file = ""; line = 0; body = (fun () -> if not (body ()) then failwith ("test failed: " ^ name)) }

let test_unit name body =
  add { library = ""; name; file = ""; line = 0; body }

let test_loc ?(library = "") ~name ~file ~line body =
  add { library; name; file; line; body = (fun () -> if not (body ()) then failwith ("test failed: " ^ name)) }

let test_unit_loc ?(library = "") ~name ~file ~line body =
  add { library; name; file; line; body }

(* ═══════════════════════════════════════════════════════════════════════════════════════ *)
(*  Assertion helpers (for use inside test bodies)                                         *)
(* ═══════════════════════════════════════════════════════════════════════════════════════ *)

exception Check_failed of string

let check name cond =
  if not cond then raise (Check_failed (Printf.sprintf "check failed: %s" name))

let check_eq name ~expected ~got =
  if expected <> got then
    raise (Check_failed (Printf.sprintf "%s\n     expected: %s\n     got:      %s" name expected got))

(* ═══════════════════════════════════════════════════════════════════════════════════════ *)
(*  Test helpers                                                                          *)
(* ═══════════════════════════════════════════════════════════════════════════════════════ *)

(* substring search — self-contained, no fennec-hunt dep. Allocation-free (compares char-by-char rather
   than cutting a [String.sub] at every position), so it stays cheap even on a multi-MB haystack such as
   a release binary — which is why the `fennec release` prod-lean scan reuses it. *)
let contains hay needle =
  let hl = String.length hay and nl = String.length needle in
  if nl = 0 then true
  else
    let rec matches i j = j = nl || (hay.[i + j] = needle.[j] && matches i (j + 1)) in
    let rec go i = i + nl <= hl && (matches i 0 || go (i + 1)) in
    go 0

let str_contains = contains

(* ═══════════════════════════════════════════════════════════════════════════════════════ *)
(*  --grep filter (same semantics as Http and Browser: substring on the test name)         *)
(* ═══════════════════════════════════════════════════════════════════════════════════════ *)

let grep =
  lazy
    (let rec scan = function
       | "--grep" :: v :: _ -> Some v
       | _ :: r -> scan r
       | [] -> None
     in
     match Array.to_list Sys.argv with _ :: rest -> scan rest | [] -> None)

let selected name = match Lazy.force grep with None -> true | Some g -> contains name g

(* ═══════════════════════════════════════════════════════════════════════════════════════ *)
(*  Execution                                                                             *)
(* ═══════════════════════════════════════════════════════════════════════════════════════ *)

let count () = List.length !registered

let loc_str e =
  if e.file = "" then "" else Printf.sprintf " %s(%s:%d)%s" (color "2" "") e.file e.line (color "0" "")

(* [in_roots roots file]: with no roots, everything is in scope; otherwise the file must match one of
   the path fragments. Substring (not strict prefix) so it works whether [file] is workspace-relative
   (dune's usual [pos_fname]) or absolute. A test registered without a location (file = "") is out of
   scope under any non-empty roots — scoped runs are for located inline tests. *)
let in_roots roots file = match roots with [] -> true | rs -> List.exists (contains file) rs

(* Dune compiles each generated main in .<local library name>.inline-tests.
   __FILE__ also identifies that main when a resident worker dynlinks it. *)
let inline_library file =
  let dir = basename (dirname file) and suffix = ".inline-tests" in
  if String.length dir > String.length suffix + 1 && dir.[0] = '.' && String.ends_with ~suffix dir then
    Some (String.sub dir 1 (String.length dir - 1 - String.length suffix))
  else None

(* Which registered tests a run executes. A library's inline tests belong to THAT library's runner
   (dune generates one per library; it passes [library]). A program that is not a library runner — a
   test/ executable — links libraries whose inline tests registered at module init too; re-running
   them there ran every linked library's tests once per such binary (43% of the gate's inline runs were
   these duplicates). So: with [library], its own + unowned tests; with [roots] (an explicit path
   scope), whatever lives there; with neither, only the unowned tests — the program's own. *)
let owned_by ~library ~roots (e : entry) =
  match library, roots with
  | Some l, _ -> (e.library = "" || String.equal e.library l) && in_roots roots e.file
  | None, (_ :: _) -> in_roots roots e.file
  | None, [] -> e.library = ""

(* ── budgets ──────────────────────────────────────────────────────────────────────────────
   An inline test is UNIT caliber (the testing ladder), and a slow unit test is a naive one: every
   owned inline test has a time budget, FENNEC_TEST_BUDGET_MS (default 50 ms). A test that truly
   needs more says so in its name, with a reason: [let%test "parses a real corpus [budget 300ms:
   200 docs]" = …]. Unowned tests — a test/ executable's own, integration caliber — have no default
   budget (a real mongod takes what it takes), only one they tag themselves.

   A budget judges the test's OWN time: wall clock minus the time its threads waited, runnable, while
   other processes held the CPUs (dune runs every library's runner at once) — never below the CPU it
   used, never above the wall clock; sleeps still count. One sample is still noisy, so a passing test
   over budget runs once more, ALONE (see [with_timing_lock]), after the rest of its library, and is
   judged by its faster run: a test that is really slow is slow both times. (Upstreamed from lfm.) *)
external runnable_ns : unit -> int = "fennec_runnable_ns" [@@noalloc]

let default_budget_ms =
  match getenv "FENNEC_TEST_BUDGET_MS" with
  | Some v -> ( match float_of_string_opt v with Some f when f > 0. -> f | _ -> 50.)
  | None -> 50.

let index_of hay needle =
  let hl = String.length hay and nl = String.length needle in
  let rec go i = if i + nl > hl then None else if String.sub hay i nl = needle then Some i else go (i + 1) in
  go 0

(* [budget <n>ms: <reason>] anywhere in the name; the reason is required *)
let tagged_budget name =
  match index_of name "[budget " with
  | None -> None
  | Some i -> (
    let tag = String.sub name i (String.length name - i) in
    try Scanf.sscanf tag "[budget %fms:%s@]" (fun ms reason -> if ms > 0. && String.trim reason <> "" then Some ms else None)
    with _ -> None)

let budget_of (e : entry) =
  match tagged_budget e.name with Some b -> Some b | None -> if e.library <> "" then Some default_budget_ms else None

(* the test's own time, in ms (see above) *)
let timed body =
  let t0 = now_ns () and c0 = cpu_ns () and r0 = runnable_ns () in
  let outcome =
    match body () with
    | () -> Ok ()
    | exception Check_failed m -> Error m
    | exception Failure m -> Error m
    | exception exn -> Error (Printexc.to_string exn)
  in
  let wall = float_of_int (now_ns () - t0) /. 1e6 in
  let used = float_of_int (cpu_ns () - c0) /. 1e6 in
  let waited = float_of_int (runnable_ns () - r0) /. 1e6 in
  (outcome, Float.min wall (Float.max (wall -. waited) used))

(* The build root this runner runs under (dune runs it in _build/default/<dir>, or a sandbox below
   _build/.sandbox/…; any `_build…` folder, as with --build-dir), or None outside a build. *)
let build_root () =
  let cwd = Sys.getcwd () in
  match index_of cwd "/_build" with
  | None -> None
  | Some i -> (
    match String.index_from_opt cwd (i + 1) '/' with Some stop -> Some (String.sub cwd 0 stop) | None -> Some cwd)

(* Runnable-wait misses contention while a test IS running (e.g. moved to an efficiency core), so the
   retry sample runs alone. Every runner of a build shares one lock file. Byte 0 admits FIRST samples
   (shared); a retry closes byte 0 before waiting for the running tests to drain, so a stream of new
   first samples cannot starve it; waiting happens outside the timer. Outside a build — or with
   FENNEC_TEST_TIMING_LOCK=off, which the dev loop's warm worker sets — no lock. *)
let with_timing_lock f =
  let no_lock () = f (fun _mode test -> test ()) in
  match build_root () with
  | _ when getenv "FENNEC_TEST_TIMING_LOCK" = Some "off" -> no_lock () (* a lone runner: the dev loop's warm worker *)
  | None -> no_lock ()
  | Some root -> (
    match lock_open (root ^ "/.fennec-timing") with
    | -1 -> no_lock ()
    | fd ->
      Fun.protect ~finally:(fun () -> lock_close fd) @@ fun () ->
      let unlock = 0 and exclusive = 1 and shared = 2 in
      let sample mode test =
        (match mode with
         | `First -> lock fd shared 0; lock fd unlock 1 (* shared on all but byte 0 *)
         | `Retry -> lock fd exclusive 1; lock fd exclusive 0 (* close byte 0, then drain *));
        Fun.protect ~finally:(fun () -> lock fd unlock 0) test
      in
      f sample)

(* every test is listed with --verbose / FENNEC_TEST_VERBOSE; by default only failures + the summary *)
let verbose = lazy (Array.exists (String.equal "--verbose") Sys.argv || truthy (getenv "FENNEC_TEST_VERBOSE"))

let run ?library ?(roots = []) () =
  (* A test run is a DEVELOPMENT context, never production — declare it once, before any test body
     runs. The framework decides dev-vs-prod from how the binary was built (Paw.Dev_proto.is_dev), but
     a test runner can be NATIVE just like a release, so the build alone can't tell them apart; this is
     the robust signal that it can't (the runtime that runs the tests sets it, independent of the
     runner's name or backend). We never override an explicit FENNEC_ENV — a test that wants to exercise
     production behaviour sets it itself. ([FENNEC_ENV] is the framework's env name; hard-coded here so
     this minimal runtime keeps its dependency-free footprint.) *)
  (match Sys.getenv_opt "FENNEC_ENV" with Some s when s <> "" -> () | _ -> setenv "FENNEC_ENV" "development");
  let tests = List.rev !registered |> List.filter (fun (e : entry) -> owned_by ~library ~roots e) in
  with_timing_lock @@ fun sample ->
  let passed = ref 0 and failed = ref 0 and skipped = ref 0 and printed = ref false in
  let timings = ref [] in
  let line glyph_s code (e : entry) ms =
    printed := true;
    Printf.printf "  %s  %s %s%s\n%!" (color code glyph_s) e.name (color "2" (Printf.sprintf "(%.1fms)" ms)) (loc_str e)
  in
  let fail e ms detail =
    incr failed;
    line (glyph "✗" "FAIL") "31" e ms;
    String.split_on_char '\n' detail |> List.iter (fun l -> Printf.printf "     %s\n%!" l)
  in
  let record (e : entry) (outcome, ms) =
    timings := (ms, e) :: !timings;
    match outcome, budget_of e with
    | Error m, _ -> fail e ms m
    | Ok (), Some budget when ms > budget ->
      fail e ms
        (Printf.sprintf
           "over its time budget: %.1f ms > %.0f ms (twice). Make it fast, or give it its own budget with a reason: \"… [budget <n>ms: <why>]\"."
           ms budget)
    | Ok (), _ ->
      incr passed;
      if Lazy.force verbose then line (glyph "✓" "ok") "32" e ms
  in
  (* the rest of the library first: two back-to-back samples can land in the same burst of load *)
  let retries = Queue.create () in
  List.iter
    (fun (e : entry) ->
      if not (selected e.name) then incr skipped
      else
        match sample `First (fun () -> timed e.body), budget_of e with
        | (Ok (), ms), Some budget when ms > budget ->
          Queue.add
            (fun () ->
              match sample `Retry (fun () -> timed e.body) with
              | Ok (), again -> record e (Ok (), Float.min ms again)
              | failed_again -> record e failed_again)
            retries
        | result, _ -> record e result)
    tests;
  Queue.iter (fun retry -> retry ()) retries;
  let total = List.fold_left (fun a (ms, _) -> a +. ms) 0. !timings in
  let slowest = List.sort (fun (a, _) (b, _) -> compare b a) !timings |> List.filteri (fun i _ -> i < 3) in
  let slow_note =
    match slowest with
    | [] -> ""
    | l -> " · slowest " ^ String.concat ", " (List.map (fun (ms, (e : entry)) -> Printf.sprintf "%s %.1fms" e.name ms) l)
  in
  let skip_note = if !skipped > 0 then Printf.sprintf " · %d skipped" !skipped else "" in
  if !printed then print_newline ();
  if !failed > 0 then
    Printf.printf "  %s%s\n%!"
      (color "31" (Printf.sprintf "%d of %d tests failed in %.1f ms" !failed (!failed + !passed) total))
      (color "2" (skip_note ^ slow_note))
  else
    Printf.printf "  %s%s\n%!" (color "32" (Printf.sprintf "%d tests passed in %.1f ms" !passed total)) (color "2" (skip_note ^ slow_note));
  if !failed > 0 then 1 else 0
