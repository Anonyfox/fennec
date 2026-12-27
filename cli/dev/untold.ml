(* See untold.mli. *)

type t = { files : string list; since : float; warnings : Diagnostics.problem list; served : Verdict.served_change; tests : Verdict.tests; is_served : bool; is_tested : bool }

let without gone list = List.filter (fun one -> not (List.mem one gone)) list

let saved before ~now files =
  match before with
  | None -> { files; since = now; warnings = []; served = No_served_change; tests = No_tests; is_served = false; is_tested = false }
  | Some t ->
    (* a file that was saved again is compiled again, and what is wrong with it is said again *)
    let warnings = List.filter (fun (problem : Diagnostics.problem) -> not (List.mem problem.file files)) t.warnings in
    { t with files = t.files @ without t.files files; warnings; is_served = false; is_tested = false }

let warned t problems = { t with warnings = t.warnings @ without t.warnings problems }

(* what a browser saw of it *)
let weight : Verdict.served_change -> int = function
  | No_served_change -> 0
  | Css_only -> 1
  | Patched -> 2
  | Full_reload -> 3
  | Backend_restart | Backend_slow | Backend_crash _ -> 4

let served t what = { t with is_served = true; served = (if weight t.served > weight what then t.served else what) }

(* the later save may concern no tests, and those of the earlier one have run all the same *)
let tested t tests = { t with is_tested = true; tests = (if tests = Verdict.No_tests then t.tests else tests) }
let is_whole t = t.is_served && t.is_tested
let files t = t.files
let since t = t.since
let wants_server t = match t.served with Patched | Backend_restart | Backend_slow | Backend_crash _ -> true | No_served_change | Css_only | Full_reload -> false

let verdict t ~now ~affected : Verdict.build_ok =
  { trigger = t.files; served = t.served; build_ms = Some ((now -. t.since) *. 1000.); warnings = t.warnings; tests = t.tests; affected }

let%test_unit "a restart whose tests failed, and then a style: one verdict has both" =
  let warning file : Diagnostics.problem = { severity = Warning; file; line = 1; col = 1; message = "Warning: look"; excerpt = []; related = [] } in
  let failed = Verdict.Tests { passed = 1; failed = 1; ms = 2.; said = "✗ adds up" } in
  let card = saved None ~now:1. [ "web/card.mlx"; "main.css" ] in
  Hunt_unit.check "a save alone is nothing to tell" (not (is_whole card));
  let card = tested (served (warned card [ warning "web/card.mlx"; warning "main.css" ]) Backend_restart) failed in
  Hunt_unit.check "with both it is" (is_whole card && wants_server card);
  let style = saved (Some card) ~now:2. [ "main.css"; "print.css" ] in
  Hunt_unit.check "and not after the next save" (not (is_whole style));
  let both = verdict (tested (served style Css_only) No_tests) ~now:3. ~affected:(Affected.classify []) in
  Hunt_unit.check "each file once" (both.trigger = [ "web/card.mlx"; "main.css"; "print.css" ]);
  Hunt_unit.check "the server was started again" (both.served = Backend_restart);
  Hunt_unit.check "since the first of them" (both.build_ms = Some 2000.);
  Hunt_unit.check "a warning of what is as it was" (both.warnings = [ warning "web/card.mlx" ]);
  Hunt_unit.check "tests that did not run again" (both.tests = failed);
  let passed = Verdict.Tests { passed = 2; failed = 0; ms = 1.; said = "" } in
  Hunt_unit.check "and those that did" ((verdict (tested style passed) ~now:3. ~affected:(Affected.classify [])).tests = passed)
