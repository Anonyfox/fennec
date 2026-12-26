(* See README.md (the package map). [Verdict] is the ONE dev-loop outcome as a sum type: what the
   server did (restart / reload / css / nothing), whether tests ran and how, or a build failure with
   parsed diagnostics. {!agent_event} encodes it for the agent journal ({!Agent_event}). One type, so
   the human UI and the agent journal can never disagree about what just happened. *)

type crash = { ending : string; said : string list }

type served_change =
  | Backend_restart
  | Backend_slow
  | Backend_crash of crash
  | Full_reload
  | Css_only
  | No_served_change

(* warm test worker timing: the child's Dynlink time + the test-run time, summed across libs *)
type warm_timing = { dynlink_ms : float; run_ms : float }

(* HOW the re-run tests ran — always stated, never silent. Warm when every lib took the resident worker
   (with its fork/dynlink/run cost); else Cold with WHY, per cold lib ("lib: reason") — a cold run is
   10–100× slower, so the agent and the human must be able to see and fix the cause. *)
type test_via = Warm of warm_timing | Cold of string list

type test_verdict =
  | Tests_not_wired
  | Tests_not_changed
  | Tests_passed of { passed : int; libs : int; ms : float; via : test_via }
  | Tests_failed of { passed : int; failed : int; libs : int; ms : float; failures : (string * string) list; via : test_via }

type ready = {
  url : string;
  dir : string;
}

type build_ok = {
  trigger : string list;
  served : served_change;
  build_ms : float option;
  warnings : Diagnostics.problem list;
  tests : test_verdict;
  affected : Affected.t;
}

type build_failed = {
  trigger : string list;
  diagnostics : Diagnostics.problem list;
  raw : string;
  last_good_serving : bool;
  affected : Affected.t;
}

type t =
  | Ready of ready
  | Build_ok of build_ok
  | Build_failed of build_failed
  | Watcher_restart of string list
  | Watcher_exit of string list
  | Server_crash of crash
  | Server_restart
  | Stopped

let trigger_label = function
  | [] -> "filesystem change"
  | [ x ] -> x
  | x :: xs -> Printf.sprintf "%s +%d" x (List.length xs)

(* the path a dune trigger names ("web/x.ml changed, and 2 more changes" -> "web/x.ml") *)
let trigger_path t = match String.index_opt t ' ' with Some i -> String.sub t 0 i | None -> t

let name_triggers ~is_dir ~written trigger =
  match written with
  | [] -> trigger
  | _ ->
    let named = List.map (fun f -> f ^ " changed") written in
    (* dune's own files the session did not write still count (a generated file, another editor) *)
    let others = List.filter (fun t -> let p = trigger_path t in not (is_dir p) && not (List.mem p written)) trigger in
    named @ others

let%test "a verdict names the files the session wrote, not dune's directory event" =
  let is_dir p = p = "." || p = "web" in
  name_triggers ~is_dir ~written:[ "server.ml"; "web/admin/admin_routes.ml" ] [ ". changed, and 6 more changes" ]
  = [ "server.ml changed"; "web/admin/admin_routes.ml changed" ]
  && name_triggers ~is_dir ~written:[ "server.ml" ] [ "server.ml changed"; "web/gen.ml changed" ] = [ "server.ml changed"; "web/gen.ml changed" ]
  && name_triggers ~is_dir ~written:[] [ ". changed" ] = [ ". changed" ]

let with_written ~is_dir ~written = function
  | Build_ok b -> Build_ok { b with trigger = name_triggers ~is_dir ~written b.trigger }
  | Build_failed b -> Build_failed { b with trigger = name_triggers ~is_dir ~written b.trigger }
  | v -> v

let served_kind = function
  | Backend_restart | Backend_slow -> "reload"
  | Backend_crash _ -> "server_crash"
  | Full_reload -> "reload"
  | Css_only -> "css"
  | No_served_change -> "idle"

let served_text = function
  | Backend_restart -> "backend restart"
  | Backend_slow -> "backend restart · the server is not up yet"
  | Backend_crash { ending; _ } -> "the server does not start: it " ^ ending
  | Full_reload -> "reload"
  | Css_only -> "css"
  | No_served_change -> "build ok · no served change"

(* " · warm" or " · cold: <first reason>[ +N more]" — one short clause on the tests line *)
let via_text = function
  | Warm _ -> " · warm"
  | Cold [] -> " · cold"
  | Cold (why :: rest) -> " · cold: " ^ why ^ (match rest with [] -> "" | _ -> Printf.sprintf " (+%d more)" (List.length rest))

let tests_text = function
  | Tests_not_wired | Tests_not_changed -> None
  | Tests_passed { passed; libs; via; _ } ->
    Some (Printf.sprintf "tests %d passed, 0 failed · %d lib%s%s" passed libs (if libs = 1 then "" else "s") (via_text via))
  | Tests_failed { passed; failed; libs; failures; via; _ } ->
    let details = failures |> List.concat_map (fun (lib, output) ->
      let lines = String.split_on_char '\n' (Dune_watch.strip_ansi output) |> List.map String.trim in
      let failed_lines = List.filter (fun line ->
        String.starts_with ~prefix:"✗ " line || String.starts_with ~prefix:"FAIL " line) lines in
      match failed_lines with
      | [] -> [lib ^ ": " ^ (List.find_opt (fun line -> line <> "") lines |> Option.value ~default:"runner failed")]
      | lines -> lines) |> List.sort_uniq String.compare |> List.filteri (fun i _ -> i < 3) in
    Some (String.concat "\n" (Printf.sprintf "tests %d passed, %d failed · %d lib%s%s"
      passed failed libs (if libs = 1 then "" else "s") (via_text via) :: details))

let%test "the tests line names the path: warm, or cold with the first reason and a count" =
  let line via = Option.get (tests_text (Tests_passed { passed = 3; libs = 2; ms = 5.; via })) in
  Hunt_unit.contains (line (Warm { dynlink_ms = 1.; run_ms = 1. })) "· warm"
  && Hunt_unit.contains (line (Cold [ "a: no warm worker"; "b: no warm worker" ])) "· cold: a: no warm worker (+1 more)"

let%test "the agent sees the failing test and source location" =
  let output = "  ok  another test\n  FAIL  empty note (0ms) (note.mlx:6)\n  1 of 2 tests failed" in
  match tests_text (Tests_failed {passed=1; failed=1; libs=1; ms=2.; via=Cold [ "cards: no warm worker" ]; failures=["cards",output]}) with
  | Some s -> Hunt_unit.contains s "empty note (0ms) (note.mlx:6)" &&
              not (Hunt_unit.contains s "another test")
  | None -> false

let diagnostic_text (p : Diagnostics.problem) =
  let loc = if p.col > 0 then Printf.sprintf "%s:%d:%d" p.file p.line p.col else Printf.sprintf "%s:%d" p.file p.line in
  (* the excerpt keeps its blanks: the mark under the line stands on them *)
  let lines = (loc :: p.excerpt) @ List.map String.trim (p.message :: p.related) in
  lines |> List.filter (fun s -> String.trim s <> "") |> String.concat "\n"

let is_error (p : Diagnostics.problem) = p.severity = Error

(* the first error; what else a compiler said of other files follows it *)
let first_diagnostic_text diagnostics raw =
  let errors, warnings = List.partition is_error diagnostics in
  match List.filteri (fun i _ -> i = 0) errors @ warnings with
  | _ :: _ as said -> String.concat "\n\n" (List.map diagnostic_text said)
  | [] ->
    raw |> String.split_on_char '\n' |> List.map String.trim |> List.filter (fun s -> s <> "") |> fun lines ->
    String.concat "\n" (List.filteri (fun i _ -> i < 8) lines)

(* what a server said before it ended, from the error that ended it on; without one, its last lines *)
let last_words said =
  let rec from_error = function l :: _ as rest when String.starts_with ~prefix:"Fatal error" l -> rest | _ :: rest -> from_error rest | [] -> [] in
  let shown = 12 in
  match from_error said with
  | [] -> List.filteri (fun i _ -> i >= List.length said - shown) said
  | error -> List.filteri (fun i _ -> i < shown) error

let with_last_words head said = String.concat "\n" (head :: (if said = [] then [] else "" :: last_words said))

let summary = function
  | Ready { url; dir } -> Printf.sprintf "ready · %s · watching %s" url dir
  | Build_ok b ->
    let base =
      match b.served with
      | No_served_change -> served_text b.served
      | _ -> Printf.sprintf "%s · %s" (trigger_label b.trigger) (served_text b.served)
    in
    let affected = Affected.short b.affected in
    let lines = if affected = "" then [ base ] else [ base; "affected: " ^ affected ] in
    let lines = match tests_text b.tests with None -> lines | Some t -> lines @ [ t ] in
    let lines = lines @ List.concat_map (fun p -> [ ""; diagnostic_text p ]) b.warnings in
    let lines = match b.served with Backend_crash { said = _ :: _ as said; _ } -> lines @ ("" :: last_words said) | _ -> lines in
    String.concat "\n" lines
  | Build_failed b ->
    let head =
      Printf.sprintf "build failed · %s%s" (trigger_label b.trigger)
        (if b.last_good_serving then " · last good build still serving" else " · server not running")
    in
    let affected = Affected.short b.affected in
    let lines = if affected = "" then [ head ] else [ head; "affected: " ^ affected ] in
    String.concat "\n" (lines @ [ ""; first_diagnostic_text b.diagnostics b.raw ])
  | Watcher_restart said -> with_last_words "dune watcher exited · restarting" said
  | Watcher_exit said -> with_last_words "dune --watch keeps exiting · restart `fennec dev`" said
  | Server_crash { ending; said } -> with_last_words ("the server " ^ ending) said
  | Server_restart -> "the server is up again"
  | Stopped -> "stopped"

let%test "build ok summary includes affected surface and tests" =
  let affected = Affected.classify [ "examples/site/web/components/nav.mlx changed" ] in
  let v = Build_ok { trigger = [ "examples/site/web/components/nav.mlx changed" ]; served = Full_reload; build_ms = Some 12.; warnings = []; tests = Tests_passed { passed = 3; libs = 1; ms = 4.; via = Warm { dynlink_ms = 1.; run_ms = 1. } }; affected } in
  let s = summary v in
  Hunt_unit.contains s "reload" && Hunt_unit.contains s "affected: component nav"
  && Hunt_unit.contains s "tests 3 passed"

let%test "a warning is said with the build that gives it, and never hides an error" =
  let affected = Affected.classify [] in
  let warned = "File \"a.ml\", line 1, characters 4-9:\nWarning 22 [preprocessor]: nobody looks at ~id\n" in
  let ok = Build_ok { trigger = [ "a.ml changed" ]; served = Full_reload; build_ms = None; warnings = Diagnostics.parse warned; tests = Tests_not_changed; affected } in
  let diagnostics = Diagnostics.parse (warned ^ "File \"b.ml\", line 2, characters 0-1:\nError: Unbound value x\n") in
  let failed = summary (Build_failed { trigger = []; diagnostics; raw = ""; last_good_serving = true; affected }) in
  let at text = Option.get (Dune_watch.find_sub failed text) in
  Hunt_unit.contains (summary ok) "a.ml:1:5\nWarning 22 [preprocessor]: nobody looks at ~id" && at "Unbound value x" < at "nobody looks at"

let%test "build failed summary carries focused diagnostic" =
  let diagnostics = Diagnostics.parse "File \"a.ml\", line 2, characters 3-8:\n2 | value\n    ^^^^^\nError: Unbound value value\n" in
  let v = Build_failed { trigger = [ "a.ml changed" ]; diagnostics; raw = ""; last_good_serving = true; affected = Affected.classify [ "a.ml changed" ] } in
  let s = summary v in
  Hunt_unit.contains s "last good build still serving" && Hunt_unit.contains s "a.ml:2:4\n2 | value\n    ^^^^^\nError"

let%test "a server that ends in silence, and one with much to say" =
  let many = List.init 40 string_of_int in
  summary (Server_crash { ending = "was killed by SIGSEGV"; said = [] }) = "the server was killed by SIGSEGV"
  && last_words many = List.filteri (fun i _ -> i >= 28) many
  && last_words (many @ ("Fatal error: x" :: many)) = "Fatal error: x" :: List.filteri (fun i _ -> i < 11) many

(* warm-path fields: a "warm" marker + the child's dynlink/run split, so an agent/hook sees the worker
   engaged and at what cost. Absent ⇒ the cold path ran (or nothing changed). *)
let via_fields = function
  | Warm { dynlink_ms; run_ms } ->
    [ ("test_via", "warm"); ("test_dynlink_ms", Printf.sprintf "%.0f" dynlink_ms); ("test_run_ms", Printf.sprintf "%.0f" run_ms) ]
  | Cold reasons -> [ ("test_via", "cold"); ("test_cold", String.concat "; " reasons) ]

let test_fields = function
  | Tests_not_wired -> [ ("tests", "not_wired") ]
  | Tests_not_changed -> [ ("tests", "not_changed") ]
  | Tests_passed { passed; libs; ms; via } ->
    [ ("tests", "passed"); ("tests_passed", string_of_int passed); ("tests_failed", "0"); ("test_libs", string_of_int libs); ("test_ms", Printf.sprintf "%.0f" ms) ]
    @ via_fields via
  | Tests_failed { passed; failed; libs; ms; via; _ } ->
    [ ("tests", "failed"); ("tests_passed", string_of_int passed); ("tests_failed", string_of_int failed); ("test_libs", string_of_int libs); ("test_ms", Printf.sprintf "%.0f" ms) ]
    @ via_fields via

let%test "test fields always say how tests ran: warm with its timing, cold with why" =
  let warm = test_fields (Tests_passed { passed = 42; libs = 1; ms = 9.; via = Warm { dynlink_ms = 7.; run_ms = 2. } }) in
  let cold = test_fields (Tests_passed { passed = 42; libs = 1; ms = 380.; via = Cold [ "cards: no warm worker" ] }) in
  List.mem ("test_via", "warm") warm
  && List.mem ("test_dynlink_ms", "7") warm
  && List.mem ("test_run_ms", "2") warm
  && List.mem ("test_via", "cold") cold
  && List.mem ("test_cold", "cards: no warm worker") cold

let fields = function
  | Ready { url; _ } -> [ ("url", url) ]
  | Build_ok b ->
    [ ("served", served_text b.served); ("affected", Affected.short b.affected) ] @ test_fields b.tests
  | Build_failed b ->
    [ ("serving", string_of_bool b.last_good_serving);
      ("affected", Affected.short b.affected);
      ("diagnostics", string_of_int (List.length b.diagnostics)) ]
  | Watcher_restart _ | Watcher_exit _ | Server_crash _ | Server_restart | Stopped -> []

(* A settle that answers no edit: every trigger is a DIRECTORY listing change (a file appeared or
   vanished — the fastlane's sync cookie, an editor's swap file, a new file nothing builds from), nothing
   was served differently, and no tests ran. The agent journal tags it ["churn"] so the post-edit hook
   never hands it to an edit as that edit's verdict. [is_dir] resolves a trigger's path (workspace-
   relative, as dune prints it). Anything else — a file trigger, several paths in one phrase, served
   work, tests — is a real verdict. *)
let is_churn ~is_dir = function
  | Build_ok { served = No_served_change; tests = Tests_not_changed | Tests_not_wired; trigger; _ } ->
    let dir_change t =
      let suffix = " changed" in
      let n = String.length t and k = String.length suffix in
      n > k && String.sub t (n - k) k = suffix && is_dir (String.sub t 0 (n - k))
    in
    trigger <> [] && List.for_all dir_change trigger
  | _ -> false

let%fixture churn_ ~trigger ?(served = No_served_change) ?(tests = Tests_not_changed) () =
  Build_ok { trigger; served; build_ms = Some 140.; warnings = []; tests; affected = Affected.classify trigger }

let%test "is_churn: a phrase dune folds several paths into is never read as a directory" =
  not (is_churn ~is_dir:(fun _ -> false) (churn_ ~trigger:[ "a changed and 3 other files changed" ] ()))

let%fixture dirs_ = [ "."; "examples/api" ]
let%fixture is_dir_ p = List.mem p dirs_

let%test "is_churn: listing-only triggers, nothing served, no tests — the sync cookie's cycle" =
  is_churn ~is_dir:is_dir_ (churn_ ~trigger:[ ". changed" ] ())
  && is_churn ~is_dir:is_dir_ (churn_ ~trigger:[ "examples/api changed"; ". changed" ] ())

let%test "is_churn: a FILE trigger, served work, or tests make it a real verdict" =
  (not (is_churn ~is_dir:is_dir_ (churn_ ~trigger:[ "examples/api/server.ml changed" ] ())))
  && (not (is_churn ~is_dir:is_dir_ (churn_ ~trigger:[ ". changed" ] ~served:Full_reload ())))
  && (not (is_churn ~is_dir:is_dir_ (churn_ ~trigger:[ ". changed" ] ~tests:(Tests_passed { passed = 1; libs = 1; ms = 2.; via = Cold [] }) ())))
  && not (is_churn ~is_dir:is_dir_ (churn_ ~trigger:[] ()))

(* The verdict's problems as line-free findings, for per-session feedback + the stop gate: each parsed
   diagnostic of a failed build, a server that does not start, each failing test of a failed run. A failed
   build whose output did not parse still yields ONE finding (its first output line), so a session is never
   told "fixed" while the build is red. *)
let findings = function
  | Build_failed { diagnostics = []; raw; _ } ->
    let text = first_diagnostic_text [] raw in
    [ Fennec_fastlane.Finding.of_diagnostic ~file:"" ~message:text ~text ]
  | Build_failed b ->
    List.map (fun (p : Diagnostics.problem) -> Fennec_fastlane.Finding.of_diagnostic ~file:p.file ~message:p.message ~text:(diagnostic_text p))
      (if List.exists is_error b.diagnostics then List.filter is_error b.diagnostics else b.diagnostics)
  | Build_ok { served; tests; _ } ->
    let crash =
      match served with
      | Backend_crash { said; _ } ->
        let words = last_words said in
        let message = match words with error :: _ -> error | [] -> served_text served in
        [ Fennec_fastlane.Finding.of_diagnostic ~file:"" ~message ~text:(String.concat "\n" (served_text served :: words)) ]
      | _ -> []
    in
    let failing =
      match tests with
      | Tests_failed { failures; _ } ->
        List.concat_map
          (fun (lib, output) ->
            String.split_on_char '\n' (Dune_watch.strip_ansi output) |> List.filter_map (Fennec_fastlane.Finding.of_test_line ~lib))
          failures
      | _ -> []
    in
    crash @ failing
  | _ -> []

let%test "findings: each parsed diagnostic of a failed build, line-free keyed" =
  let p line : Diagnostics.problem =
    { severity = Diagnostics.Error; file = "a.ml"; line; col = 3; message = "Error: Unbound value x"; excerpt = []; related = [] }
  in
  let failed ds = Build_failed { trigger = [ "a.ml changed" ]; diagnostics = ds; raw = ""; last_good_serving = true; affected = Affected.classify [] } in
  match findings (failed [ p 4 ]), findings (failed [ p 9 ]) with
  | [ a ], [ b ] -> a.key = b.key && a.file = "a.ml" && Hunt_unit.contains a.text "a.ml:4:3"
  | _ -> false

let%test "findings: an unparsed failed build still yields one (never a false 'fixed')" =
  let v = Build_failed { trigger = []; diagnostics = []; raw = "ld: symbol not found\nmore"; last_good_serving = false; affected = Affected.classify [] } in
  match findings v with [ f ] -> Hunt_unit.contains f.text "ld: symbol not found" | _ -> false

let%test "findings: each failing test of a failed run; a clean verdict has none" =
  let tests = Tests_failed { passed = 1; failed = 2; libs = 1; ms = 1.; via = Warm { dynlink_ms = 0.; run_ms = 0. };
                             failures = [ ("lib", "  ✗  a (1.0ms) (x.ml:3)\n     detail\n  ✗  b (2.0ms) (x.ml:9)\n  1 of 3 tests failed") ] } in
  let ok tests = Build_ok { trigger = [ "x.ml changed" ]; served = Full_reload; build_ms = None; warnings = []; tests; affected = Affected.classify [] } in
  List.map (fun (f : Fennec_fastlane.Finding.t) -> f.key) (findings (ok tests)) = [ "test|lib|a"; "test|lib|b" ]
  && findings (ok Tests_not_changed) = []

let agent_event = function
  | Ready _ as v -> ("ready", summary v, [], None, fields v)
  | Build_ok b as v -> (served_kind b.served, summary v, b.trigger, b.build_ms, fields v)
  | Build_failed b as v -> ("build_failed", summary v, b.trigger, None, fields v)
  | Watcher_restart _ as v -> ("watcher_restart", summary v, [], None, [])
  | Watcher_exit _ as v -> ("watcher_exit", summary v, [], None, [])
  | Server_crash _ as v -> ("server_crash", summary v, [], None, [])
  | Server_restart as v -> ("server_restart", summary v, [], None, [])
  | Stopped as v -> ("stopped", summary v, [], None, [])

let%test "a server that an edit keeps from starting: the edit, how it ended, its error with the place, one finding" =
  let raised = [ "Fatal error: exception Failure(\"no\")"; "Called from Server in file \"server.ml\", line 3, characters 8-22" ] in
  let trigger = [ "server.ml changed" ] in
  let v = Build_ok { trigger; served = Backend_crash { ending = "exited with code 2"; said = "starting" :: raised }; build_ms = None; warnings = []; tests = Tests_not_changed; affected = Affected.classify [] } in
  let kind, summary, about, _, _ = agent_event v in
  kind = "server_crash" && about = trigger
  && summary = "server.ml changed · the server does not start: it exited with code 2\n\n" ^ String.concat "\n" raised
  && match findings v with [ f ] -> Hunt_unit.contains f.key "Failure" && Hunt_unit.contains f.text "server.ml" | _ -> false

(* Warm (summed timing) iff EVERY re-run lib took the worker; else Cold with each cold lib's reason *)
let via_of_summary (s : Dev_tests.summary) =
  let rs = s.Dev_tests.results in
  let cold = List.filter_map (fun (r : Dev_tests.result) -> match r.Dev_tests.via with Dev_tests.Cold why -> Some (r.Dev_tests.lib ^ ": " ^ why) | Dev_tests.Warm -> None) rs in
  if cold = [] then
    Warm
      { dynlink_ms = List.fold_left (fun a (r : Dev_tests.result) -> a +. r.Dev_tests.dynlink_ms) 0. rs;
        run_ms = List.fold_left (fun a (r : Dev_tests.result) -> a +. r.Dev_tests.run_ms) 0. rs }
  else Cold (List.sort_uniq String.compare cold)

let%test "via_of_summary: Warm only when every lib was warm; else each cold lib's reason" =
  let mk lib via : Dev_tests.result =
    { lib; target = lib; passed = 1; failed = 0; output = ""; ms = 1.; via; dynlink_ms = 5.; run_ms = 3. }
  in
  let all_warm : Dev_tests.summary = { results = [ mk "a" Dev_tests.Warm; mk "b" Dev_tests.Warm ]; total_passed = 2; total_failed = 0; ms = 2. } in
  let mixed : Dev_tests.summary = { results = [ mk "a" Dev_tests.Warm; mk "b" (Dev_tests.Cold "no warm worker") ]; total_passed = 2; total_failed = 0; ms = 2. } in
  (match via_of_summary all_warm with Warm { dynlink_ms; run_ms } -> dynlink_ms = 10. && run_ms = 6. | Cold _ -> false)
  && via_of_summary mixed = Cold [ "b: no warm worker" ]

let tests_of_summary = function
  | None -> Tests_not_changed
  | Some s when s.Dev_tests.total_failed = 0 ->
    Tests_passed { passed = s.Dev_tests.total_passed; libs = List.length s.Dev_tests.results; ms = s.Dev_tests.ms; via = via_of_summary s }
  | Some s ->
    Tests_failed
      { passed = s.Dev_tests.total_passed;
        failed = s.Dev_tests.total_failed;
        libs = List.length s.Dev_tests.results;
        ms = s.Dev_tests.ms;
        via = via_of_summary s;
        failures =
          List.filter_map
            (fun (r : Dev_tests.result) -> if r.Dev_tests.failed > 0 then Some (r.Dev_tests.lib, String.trim r.Dev_tests.output) else None)
            s.Dev_tests.results }
