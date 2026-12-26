(* See untold.mli. *)

type t = { trigger : string list; served : Verdict.served_change; build_ms : float option; warnings : Diagnostics.problem list; tests : Dev_tests.summary option }

(* what a browser saw of it *)
let weight : Verdict.served_change -> int = function
  | No_served_change -> 0
  | Css_only -> 1
  | Full_reload -> 2
  | Backend_restart | Backend_slow | Backend_crash _ -> 3

(* dune compiles a file again only when it has changed, so what it said of another one still holds *)
let warnings_after earlier later =
  let changed = List.map Verdict.trigger_path later.trigger @ List.map (fun (p : Diagnostics.problem) -> p.file) later.warnings in
  List.filter (fun (p : Diagnostics.problem) -> not (List.mem p.file changed)) earlier.warnings @ later.warnings

let after earlier later =
  match earlier with
  | None -> later
  | Some earlier ->
    { trigger = earlier.trigger @ List.filter (fun file -> not (List.mem file earlier.trigger)) later.trigger;
      served = (if weight earlier.served > weight later.served then earlier.served else later.served);
      build_ms = (if later.build_ms = None then earlier.build_ms else later.build_ms);
      warnings = warnings_after earlier later;
      tests = (match (earlier.tests, later.tests) with Some was, Some is -> Some (Dev_tests.join was is) | None, tests | tests, None -> tests) }

let%test_unit "a restart whose tests failed, and then a style: one verdict has both" =
  let failed : Dev_tests.summary =
    { results = [ { lib = "cards"; target = "cards"; passed = 1; failed = 1; output = "✗ adds up"; ms = 2.; via = Warm; dynlink_ms = 1.; run_ms = 1. } ];
      total_passed = 1; total_failed = 1; ms = 2. }
  in
  let warning file : Diagnostics.problem = { severity = Warning; file; line = 1; col = 1; message = "Warning: look"; excerpt = []; related = [] } in
  let restart = { trigger = [ "web/cards.mlx changed"; ". changed" ]; served = Backend_restart; build_ms = Some 300.; warnings = [ warning "web/cards.mlx"; warning "main.css" ]; tests = Some failed } in
  let style = { trigger = [ ". changed"; "main.css changed" ]; served = Css_only; build_ms = Some 40.; warnings = []; tests = None } in
  Hunt_unit.check "nothing was untold" (after None style = style);
  let both = after (Some restart) style in
  Hunt_unit.check "each file once" (both.trigger = [ "web/cards.mlx changed"; ". changed"; "main.css changed" ]);
  Hunt_unit.check "the server was started again" (both.served = Backend_restart);
  Hunt_unit.check "how long the last build took" (both.build_ms = Some 40.);
  Hunt_unit.check "a warning of what is as it was" (both.warnings = [ warning "web/cards.mlx" ]);
  Hunt_unit.check "tests that did not run again" (both.tests = Some failed);
  let again = { style with tests = Some { failed with results = List.map (fun (r : Dev_tests.result) -> { r with passed = 2; failed = 0 }) failed.results } } in
  Hunt_unit.check "and that did" ((Option.get (after (Some restart) again).tests).total_failed = 0)

let verdict t ~affected : Verdict.build_ok =
  { trigger = t.trigger; served = t.served; build_ms = t.build_ms; warnings = t.warnings; tests = Verdict.tests_of_summary t.tests; affected }
