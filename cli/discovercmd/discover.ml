open Fennec_discover_core.Discover_model

(* the embedded index, inflated and unmarshaled once per process (a test run asks for it per check) *)
let snapshot =
  let s = lazy (Snapshot_data.snapshot ()) in
  fun () -> Lazy.force s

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

let check () = let s = snapshot () in Fennec_discover_core.Golden.check s @ Fennec_discover_core.Golden.check_answers s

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

let%test "bare discover (no task) teaches the tool, not a browse card" =
  let u = run { json = false; more = false; query = None; why = None; browse = None } in
  Fennec_hunt_unit.str_contains u "find the Fennec way for a task"
  && Fennec_hunt_unit.str_contains u "--browse"
  && Fennec_hunt_unit.str_contains u "--why"
  && not (Fennec_hunt_unit.str_contains u "Public surface")

(* the golden task set is the ranker's regression oracle — it gates every commit, not only
   `fennec test docs --discover` *)
let%test "the golden tasks land in their area with their receipts [budget 10000ms: two cards for each of 22 tasks, first-touch tokenization of the index]" =
  match Fennec_discover_core.Golden.check (snapshot ()) with
  | [] -> true
  | failures -> List.iter prerr_endline failures; false

(* the answer suite: everyday phrasings, each judged by the card's headline *)
let%test "everyday tasks headline their answer [budget 90000ms: one card for each of 177 tasks]" =
  match Fennec_discover_core.Golden.check_answers (snapshot ()) with
  | [] -> true
  | failures -> List.iter prerr_endline failures; false
