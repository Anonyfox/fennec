open Fennec_discover_core.Discover_model

(* the embedded index, inflated and unmarshaled once per process (a test run asks for it per check) *)
let snapshot =
  let s = lazy (Snapshot_data.snapshot ()) in
  fun () -> Lazy.force s

let%test "embedded snapshot parses [budget 400ms: inflates + parses the whole embedded index]" =
  let s = snapshot () in
  s.schema_version = Fennec_discover_core.Snapshot.schema_version

(* ids key the ranker's per-entry memos: a shared id would hand one entry another's words, and the
   answer would depend on which was asked first *)
let%test "every item and evidence id in the index is unique [budget 400ms: hashes every id of the embedded index]" =
  let s = snapshot () in
  let dups ids =
    let seen = Hashtbl.create 4096 in
    List.filter (fun id -> if Hashtbl.mem seen id then true else (Hashtbl.replace seen id (); false)) ids
  in
  let d =
    dups (List.map (fun (i : Fennec_discover_core.Discover_model.public_item) -> i.id) s.public_items)
    @ dups (List.map (fun (e : Fennec_discover_core.Discover_model.evidence) -> e.id) s.evidence)
  in
  List.iter (fun id -> prerr_endline ("duplicate id: " ^ id)) d;
  d = []

let%test "a file fur.mli re-exports indexes at the path an app writes (Fur.Time.date, not Fur.date)" =
  let ids = List.map (fun (i : Fennec_discover_core.Discover_model.public_item) -> i.id) (snapshot ()).public_items in
  List.mem "api:Fur.Time.date" ids && List.mem "api:Fur.Url.with_query" ids && not (List.mem "api:Fur.date" ids)

(* The tool's own how-to, printed when `fennec discover` is run with nothing to discover. So the
   discover tool teaches itself from inside the CLI — you don't need to have read a README to learn
   what it is or how to drive it. Kept terminal-shaped (one screen, plain text). *)
let usage =
  String.concat "\n"
    [
      "fennec discover — find the Fennec way for a task, before you edit.";
      "";
      "This is NOT symbol lookup (your editor, LSP, and grep do that once you know the name). It";
      "answers the earlier question — \"what does Fennec already provide for this, and which public";
      "path do I use?\" — from the shipped, source-generated snapshot, with a source-backed example";
      "and a guided next step. Run it before guessing an API from memory.";
      "";
      "Plan a task (the default — describe what you want to do):";
      "  fennec discover \"protect a route with basic auth\"";
      "  fennec discover \"add signed cookie-backed sessions\"";
      "  fennec discover \"build an SSR page with a local counter\"";
      "  fennec discover \"write an HTTP test\"";
      "";
      "Explore a module surface:";
      "  fennec discover --browse Paw";
      "  fennec discover --browse Fennec.Accounts";
      "";
      "Explain one id (copy it from a card's Next: line):";
      "  fennec discover --why api:Paw.Session.make";
      "";
      "Flags: --more expands a card · --json emits the same card as schema-versioned JSON (for agents).";
      "";
    ]

let run opts =
  match (opts.query, opts.why, opts.browse) with
  | None, None, None when not opts.json -> usage
  | _ ->
    let card = Fennec_discover_core.Query.run (snapshot ()) opts in
    if opts.json then Fennec_discover_core.Render_json.render card ^ "\n"
    else Fennec_discover_core.Render_text.render card

let%test "bare discover (no task) teaches the tool, not a browse card" =
  let u = run { json = false; more = false; query = None; why = None; browse = None } in
  Hunt_unit.contains u "find the Fennec way for a task"
  && Hunt_unit.contains u "--browse"
  && Hunt_unit.contains u "--why"
  && not (Hunt_unit.contains u "Public surface")

let check () = let s = snapshot () in Fennec_discover_core.Golden.check s @ Fennec_discover_core.Golden.check_answers s

(* The golden tasks and the everyday phrasings are the ranker's regression oracle: they gate every commit,
   not only [fennec test docs --discover]. In parts, so that several processes share them. *)
let holds check = match check (snapshot ()) with [] -> true | failures -> List.iter prerr_endline failures; false
let%fixture tasks part = holds (Fennec_discover_core.Golden.check ~part)

let%test "golden tasks land in their area with their receipts, 1 of 2 [budget 10000ms: 22 cards from the whole index]" = tasks (0, 2)
let%test "golden tasks land in their area with their receipts, 2 of 2 [budget 10000ms: 22 cards from the whole index]" = tasks (1, 2)

let answers part = holds (Fennec_discover_core.Golden.check_answers ~part)
let%test "everyday tasks headline their answer, 1 of 4 [budget 10000ms: 45 cards from the whole index]" = answers (0, 4)
let%test "everyday tasks headline their answer, 2 of 4 [budget 10000ms: 44 cards from the whole index]" = answers (1, 4)
let%test "everyday tasks headline their answer, 3 of 4 [budget 10000ms: 44 cards from the whole index]" = answers (2, 4)
let%test "everyday tasks headline their answer, 4 of 4 [budget 10000ms: 44 cards from the whole index]" = answers (3, 4)
