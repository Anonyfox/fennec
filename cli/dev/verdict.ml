(* See verdict.mli. *)

type crash = { ending : string; said : string list }

type served_change =
  | Backend_restart
  | Backend_slow
  | Backend_crash of crash
  | Patched
  | Full_reload
  | Css_only
  | No_served_change

type tests = No_tests | Tests of { passed : int; failed : int; ms : float; said : string }

type ready = {
  url : string;
  dir : string;
}

type build_ok = {
  trigger : string list;
  served : served_change;
  build_ms : float option;
  warnings : Diagnostics.problem list;
  tests : tests;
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
  | Server_crash of crash
  | Server_restart
  | Stopped

let trigger_label = function
  | [] -> "nothing changed"
  | [ file ] -> file ^ " changed"
  | file :: more -> Printf.sprintf "%s changed +%d" file (List.length more)

let served_kind = function
  | Backend_restart | Backend_slow -> "reload"
  | Backend_crash _ -> "server_crash"
  | Patched -> "reload"
  | Full_reload -> "reload"
  | Css_only -> "css"
  | No_served_change -> "idle"

let served_text = function
  | Backend_restart -> "backend restart"
  | Backend_slow -> "backend restart · the server is not up yet"
  | Backend_crash { ending; _ } -> "the server does not start: it " ^ ending
  | Patched -> "taken over by the open pages"
  | Full_reload -> "reload"
  | Css_only -> "css"
  | No_served_change -> "build ok · no served change"

(* the lines that name a test which failed, or else the first that says anything *)
let failing_lines said =
  let lines = List.map String.trim (String.split_on_char '\n' (Diagnostics.strip_ansi said)) in
  match List.filter (fun line -> String.starts_with ~prefix:"✗ " line || String.starts_with ~prefix:"FAIL " line) lines with
  | [] -> List.filteri (fun i _ -> i < 1) (List.filter (( <> ) "") lines)
  | failing -> failing

let tests_text = function
  | No_tests -> None
  | Tests { passed; failed = 0; _ } -> Some (Printf.sprintf "tests %d passed, 0 failed" passed)
  | Tests { passed; failed; said; _ } ->
    let shown = 3 in
    Some (String.concat "\n" (Printf.sprintf "tests %d passed, %d failed" passed failed :: List.filteri (fun i _ -> i < shown) (List.sort_uniq compare (failing_lines said))))

let%test "of tests those that failed are named" =
  let said = "  ok  another test\n  FAIL  empty note (0ms) (note.mlx:6)\n  1 of 2 tests failed" in
  tests_text (Tests { passed = 1; failed = 1; ms = 2.; said }) = Some "tests 1 passed, 1 failed\nFAIL  empty note (0ms) (note.mlx:6)"
  && tests_text (Tests { passed = 3; failed = 0; ms = 2.; said = "" }) = Some "tests 3 passed, 0 failed" && tests_text No_tests = None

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
  | Server_crash { ending; said } -> with_last_words ("the server " ^ ending) said
  | Server_restart -> "the server is up again"
  | Stopped -> "stopped"

let%test "build ok summary includes affected surface and tests" =
  let affected = Affected.classify [ "examples/site/web/components/nav.mlx" ] in
  let v = Build_ok { trigger = [ "examples/site/web/components/nav.mlx" ]; served = Full_reload; build_ms = Some 12.; warnings = []; tests = Tests { passed = 3; failed = 0; ms = 4.; said = "" }; affected } in
  let s = summary v in
  Hunt_unit.contains s "reload" && Hunt_unit.contains s "affected: component nav"
  && Hunt_unit.contains s "tests 3 passed"

let%test "a warning is said with the build that gives it, and never hides an error" =
  let affected = Affected.classify [] in
  let warned = "File \"a.ml\", line 1, characters 4-9:\nWarning 22 [preprocessor]: nobody looks at ~id\n" in
  let ok = Build_ok { trigger = [ "a.ml" ]; served = Full_reload; build_ms = None; warnings = Diagnostics.parse warned; tests = No_tests; affected } in
  let diagnostics = Diagnostics.parse (warned ^ "File \"b.ml\", line 2, characters 0-1:\nError: Unbound value x\n") in
  let failed = summary (Build_failed { trigger = []; diagnostics; raw = ""; last_good_serving = true; affected }) in
  let at text = Option.get (Diagnostics.find_sub failed text) in
  Hunt_unit.contains (summary ok) "a.ml:1:5\nWarning 22 [preprocessor]: nobody looks at ~id" && at "Unbound value x" < at "nobody looks at"

let%test "build failed summary carries focused diagnostic" =
  let diagnostics = Diagnostics.parse "File \"a.ml\", line 2, characters 3-8:\n2 | value\n    ^^^^^\nError: Unbound value value\n" in
  let v = Build_failed { trigger = [ "a.ml" ]; diagnostics; raw = ""; last_good_serving = true; affected = Affected.classify [ "a.ml" ] } in
  let s = summary v in
  Hunt_unit.contains s "last good build still serving" && Hunt_unit.contains s "a.ml:2:4\n2 | value\n    ^^^^^\nError"

let%test "a server that ends in silence, and one with much to say" =
  let many = List.init 40 string_of_int in
  summary (Server_crash { ending = "was killed by SIGSEGV"; said = [] }) = "the server was killed by SIGSEGV"
  && last_words many = List.filteri (fun i _ -> i >= 28) many
  && last_words (many @ ("Fatal error: x" :: many)) = "Fatal error: x" :: List.filteri (fun i _ -> i < 11) many

let test_fields = function
  | No_tests -> [ ("tests", "none") ]
  | Tests { passed; failed; ms; _ } ->
    [ ("tests", if failed = 0 then "passed" else "failed"); ("tests_passed", string_of_int passed); ("tests_failed", string_of_int failed); ("test_ms", Printf.sprintf "%.0f" ms) ]

let fields = function
  | Ready { url; _ } -> [ ("url", url) ]
  | Build_ok b ->
    [ ("served", served_text b.served); ("affected", Affected.short b.affected) ] @ test_fields b.tests
  | Build_failed b ->
    [ ("serving", string_of_bool b.last_good_serving);
      ("affected", Affected.short b.affected);
      ("diagnostics", string_of_int (List.length b.diagnostics)) ]
  | Server_crash _ | Server_restart | Stopped -> []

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
      | Tests { failed; said; _ } when failed > 0 -> List.filter_map Fennec_fastlane.Finding.of_test_line (String.split_on_char '\n' (Diagnostics.strip_ansi said))
      | _ -> []
    in
    crash @ failing
  | _ -> []

let%test "findings: each parsed diagnostic of a failed build, line-free keyed" =
  let p line : Diagnostics.problem =
    { severity = Diagnostics.Error; file = "a.ml"; line; col = 3; message = "Error: Unbound value x"; excerpt = []; related = [] }
  in
  let failed ds = Build_failed { trigger = [ "a.ml" ]; diagnostics = ds; raw = ""; last_good_serving = true; affected = Affected.classify [] } in
  match findings (failed [ p 4 ]), findings (failed [ p 9 ]) with
  | [ a ], [ b ] -> a.key = b.key && a.file = "a.ml" && Hunt_unit.contains a.text "a.ml:4:3"
  | _ -> false

let%test "findings: an unparsed failed build still yields one (never a false 'fixed')" =
  let v = Build_failed { trigger = []; diagnostics = []; raw = "ld: symbol not found\nmore"; last_good_serving = false; affected = Affected.classify [] } in
  match findings v with [ f ] -> Hunt_unit.contains f.text "ld: symbol not found" | _ -> false

let%test "findings: each failing test of a failed run; a clean verdict has none" =
  let tests = Tests { passed = 1; failed = 2; ms = 1.; said = "  ✗  a (1.0ms) (x.ml:3)\n     detail\n  ✗  b (2.0ms) (x.ml:9)\n  1 of 3 tests failed" } in
  let ok tests = Build_ok { trigger = [ "x.ml" ]; served = Full_reload; build_ms = None; warnings = []; tests; affected = Affected.classify [] } in
  List.map (fun (f : Fennec_fastlane.Finding.t) -> f.key) (findings (ok tests)) = [ "test|x.ml|a"; "test|x.ml|b" ]
  && findings (ok No_tests) = []

let agent_event = function
  | Ready _ as v -> ("ready", summary v, [], None, fields v)
  | Build_ok b as v -> (served_kind b.served, summary v, b.trigger, b.build_ms, fields v)
  | Build_failed b as v -> ("build_failed", summary v, b.trigger, None, fields v)
  | Server_crash _ as v -> ("server_crash", summary v, [], None, [])
  | Server_restart as v -> ("server_restart", summary v, [], None, [])
  | Stopped as v -> ("stopped", summary v, [], None, [])

let%test "a server that an edit keeps from starting: the edit, how it ended, its error with the place, one finding" =
  let raised = [ "Fatal error: exception Failure(\"no\")"; "Called from Server in file \"server.ml\", line 3, characters 8-22" ] in
  let trigger = [ "server.ml" ] in
  let v = Build_ok { trigger; served = Backend_crash { ending = "exited with code 2"; said = "starting" :: raised }; build_ms = None; warnings = []; tests = No_tests; affected = Affected.classify [] } in
  let kind, summary, about, _, _ = agent_event v in
  kind = "server_crash" && about = trigger
  && summary = "server.ml changed · the server does not start: it exited with code 2\n\n" ^ String.concat "\n" raised
  && match findings v with [ f ] -> Hunt_unit.contains f.key "Failure" && Hunt_unit.contains f.text "server.ml" | _ -> false
