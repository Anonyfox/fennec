(* [fennec doctor] — diagnose the .mlx dialect toolchain reaching the user's machine. See doctor.mli.

   Split into (1) PURE report-building over already-gathered facts (unit-tested with no IO) and
   (2) thin IO probes (`command -v`, the dune-project read). The pure half is the part that can be
   wrong (which remedy, the all-ok verdict), so it is the part the tests pin down. *)

type tool = {
  name : string;
  found : bool;
  required : bool;
  purpose : string;
  remedy : string;
}

type project = { dune_project : string option; dialect_ok : bool }

(* what a [dune-project] needs for its [.mlx], as `fennec new` writes it too *)
let stanza =
  "(dialect\n\
  \ (name mlx)\n\
  \ (implementation\n\
  \  (extension mlx)\n\
  \  (merlin_reader fur)\n\
  \  (preprocess\n\
  \   (run %{bin:fur} mlx %{input-file}))))"

(* and what a workspace needs, for both sides of an app *)
let workspace =
  {tmpl|(lang dune 3.17)

; The server, with the tests that stand in the code. `fennec release` builds without them.
(context
 (default
  (instrument_with hunt.ppx)))

; The same code for the browser, without what only the server does.
(context
 (default
  (name browser)
  (host default)))
|tmpl}

(* the text without comments, and without the blanks that mean nothing *)
let plain text =
  let line l = match String.index_opt l ';' with Some i -> String.sub l 0 i | None -> l in
  let words = String.concat " " (List.map line (String.split_on_char '\n' text)) |> String.map (function '\t' | '\r' -> ' ' | c -> c) in
  let words = List.filter (( <> ) "") (String.split_on_char ' ' words) in
  String.concat "(" (List.map String.trim (String.split_on_char '(' (String.concat " " words)))

let contains_sub s sub =
  let n = String.length sub and m = String.length s in
  let rec go i = i + n <= m && (String.sub s i n = sub || go (i + 1)) in
  go 0

let text_declares_dialect text = contains_sub (plain text) (plain stanza)

let%test "dialect detector accepts the canonical stanza" =
  text_declares_dialect stanza

let%test "dialect detector accepts the workspace-style multiline stanza" =
  let t =
    "(lang dune 3.16)\n(generate_opam_files true)\n\n(dialect\n (name mlx)\n (implementation\n  (extension mlx)\n  (merlin_reader fur)\n  (preprocess\n   (run %{bin:fur} mlx %{input-file}))))\n\n(package (name foo))"
  in
  text_declares_dialect t

let%test "dialect detector rejects a dune-project with no dialect" =
  not (text_declares_dialect "(lang dune 3.16)\n(package (name foo))")

let%test "dialect detector rejects a NON-mlx dialect" =
  not (text_declares_dialect "(dialect (name reason) (implementation (extension re)))")

let%test "dialect detector ignores a commented-out stanza" =
  not (text_declares_dialect (String.concat "\n; " ("" :: String.split_on_char '\n' stanza)))

let%test "dialect detector knows it in one line, with a comment in it, and not the one of before fur" =
  text_declares_dialect "(dialect (name mlx)\n ; JSX\n (implementation (extension mlx) (merlin_reader fur) (preprocess (run %{bin:fur} mlx %{input-file}))))"
  && not (text_declares_dialect "(dialect (name mlx) (implementation (extension mlx) (merlin_reader fennec-mlx) (preprocess (run %{bin:fennec} mlx-pp %{input-file}))))")

(* ── PURE: render the report ─────────────────────────────────────────────────────────────────────
   Layout: a header, one line per tool (✓/✗ + name + purpose), then the dialect-stanza line, then —
   if anything is wrong — a REMEDIES block with the exact fix per missing piece, else a green OK. *)
let render (tty : Tty.t) ~(tools : tool list) ~(project : project) : string * bool =
  let green s = Tty.sgr tty "32" s in
  let red s = Tty.sgr tty "31" s in
  let yellow s = Tty.sgr tty "33" s in
  let dim s = Tty.sgr tty "2" s in
  let bold s = Tty.sgr tty "1" s in
  let ok_mark = green "✓" and bad_mark s = if s then red "✗" else yellow "•" in
  let b = Buffer.create 1024 in
  let line fmt = Printf.ksprintf (fun s -> Buffer.add_string b s; Buffer.add_char b '\n') fmt in
  line "%s" (bold "fennec doctor — .mlx toolchain check");
  line "";
  (* tools *)
  List.iter
    (fun t ->
      let mark = if t.found then ok_mark else bad_mark t.required in
      let status = if t.found then "" else if t.required then dim "  (missing — required)" else dim "  (missing — optional)" in
      line "  %s %-26s %s%s" mark t.name (dim t.purpose) status)
    tools;
  (* dialect stanza *)
  let dialect_mark = if project.dialect_ok then ok_mark else bad_mark true in
  let where = match project.dune_project with Some p -> p | None -> "(no dune-project found)" in
  line "  %s %-26s %s" dialect_mark "(dialect (name mlx) …)" (dim (Printf.sprintf "in %s" where));
  (* verdict + remedies *)
  let missing_required = List.filter (fun t -> t.required && not t.found) tools in
  let missing_optional = List.filter (fun t -> (not t.required) && not t.found) tools in
  let dialect_bad = not project.dialect_ok in
  let all_ok = missing_required = [] && not dialect_bad in
  line "";
  if all_ok then begin
    line "%s" (green "toolchain OK — your web app will build and the editor will light up.");
    if missing_optional <> [] then
      List.iter
        (fun t -> line "%s %s" (yellow "note:") (Printf.sprintf "%s is absent (optional) — %s" t.name t.remedy))
        missing_optional
  end
  else begin
    line "%s" (red "toolchain INCOMPLETE — fix the items below, then re-run `fennec doctor`.");
    line "";
    line "%s" (bold "remedies:");
    (* each remedy once: one package brings several tools *)
    let seen = Hashtbl.create 8 in
    let emit_remedy label remedy =
      let key = remedy in
      if not (Hashtbl.mem seen key) then begin
        Hashtbl.add seen key ();
        line "  %s" (bold ("• " ^ label));
        List.iter (fun l -> line "      %s" l) (String.split_on_char '\n' remedy)
      end
    in
    List.iter (fun t -> emit_remedy (t.name ^ " (missing)") t.remedy) missing_required;
    if dialect_bad then
      emit_remedy "dune-project has no dialect for .mlx, or another one — it should be this, at top level:"
        stanza;
    (* optional tools: list after the required fixes, as warnings, since they don't block the build *)
    if missing_optional <> [] then begin
      line "";
      List.iter
        (fun t -> line "  %s %s" (yellow "(optional)") (Printf.sprintf "%s — %s" t.name t.remedy))
        missing_optional
    end
  end;
  (Buffer.contents b, all_ok)

(* render: a required tool missing ⇒ not ok, remedy printed *)
let%test "render: missing required fennec ⇒ all_ok=false + prints `opam install fennec`" =
  let tools =
    [ { name = "fennec"; found = false; required = true; purpose = "p"; remedy = "opam install fennec" };
      { name = "ocamlmerlin-fur"; found = true; required = true; purpose = "p"; remedy = "opam install fennec" } ]
  in
  let text, ok = render Tty.plain ~tools ~project:{ dune_project = Some "/x/dune-project"; dialect_ok = true } in
  let re s = let n = String.length s and m = String.length text in let rec go i = i + n <= m && (String.sub text i n = s || go (i+1)) in go 0 in
  (not ok) && re "opam install fennec" && re "INCOMPLETE"

(* render: an OPTIONAL tool missing does NOT fail the verdict (e.g. node, or the optional ocamlmerlin-mlx) *)
let%test "render: missing optional node ⇒ still all_ok=true" =
  let tools =
    [ { name = "fennec"; found = true; required = true; purpose = "p"; remedy = "opam install fennec" };
      { name = "node"; found = false; required = false; purpose = "p"; remedy = "install node" } ]
  in
  let _text, ok = render Tty.plain ~tools ~project:{ dune_project = Some "/x/dune-project"; dialect_ok = true } in
  ok

(* render: the optional ocamlmerlin-mlx missing does NOT fail the verdict (it is an editor upgrade) *)
let%test "render: missing optional ocamlmerlin-mlx ⇒ still all_ok=true, noted as optional" =
  let tools =
    [ { name = "fennec"; found = true; required = true; purpose = "p"; remedy = "r" };
      { name = "ocamlmerlin-mlx"; found = false; required = false; purpose = "p"; remedy = "opam install ocamlmerlin-mlx" } ]
  in
  let text, ok = render Tty.plain ~tools ~project:{ dune_project = Some "/x/dune-project"; dialect_ok = true } in
  let re s = let n = String.length s and m = String.length text in let rec go i = i + n <= m && (String.sub text i n = s || go (i+1)) in go 0 in
  ok && re "toolchain OK" && re "ocamlmerlin-mlx"

(* render: identical remedies are de-duplicated (fennec + ocamlmerlin-fur both say install fennec) *)
let%test "render: duplicate remedies appear once" =
  let tools =
    [ { name = "fennec"; found = false; required = true; purpose = "p"; remedy = "opam install fennec" };
      { name = "ocamlmerlin-fur"; found = false; required = true; purpose = "p"; remedy = "opam install fennec" } ]
  in
  let text, _ok = render Tty.plain ~tools ~project:{ dune_project = Some "/x/dune-project"; dialect_ok = true } in
  (* count occurrences of the remedy body line *)
  let count_sub s sub =
    let n = String.length sub and m = String.length s in
    let rec go i acc = if i + n > m then acc else if String.sub s i n = sub then go (i+1) (acc+1) else go (i+1) acc in
    go 0 0
  in
  count_sub text "opam install fennec" = 1

(* render: all present, with a dialect stanza → OK + green verdict *)
let%fixture all_present_tools =
  [ { name = "fennec"; found = true; required = true; purpose = "p"; remedy = "r" };
    { name = "ocamlmerlin-fur"; found = true; required = true; purpose = "p"; remedy = "opam install fennec" };
    { name = "node"; found = true; required = false; purpose = "p"; remedy = "r" } ]

let%test "render: all present + dialect ⇒ all_ok=true, says toolchain OK" =
  let text, ok = render Tty.plain ~tools:all_present_tools ~project:{ dune_project = Some "/x/dune-project"; dialect_ok = true } in
  ok && (let re s = let n = String.length s and m = String.length text in let rec go i = i + n <= m && (String.sub text i n = s || go (i+1)) in go 0 in re "toolchain OK")

(* render: dialect stanza missing ⇒ not ok, the verbatim stanza is printed *)
let%test "render: missing dialect stanza ⇒ all_ok=false + prints the paste-in stanza" =
  let text, ok = render Tty.plain ~tools:all_present_tools ~project:{ dune_project = Some "/x/dune-project"; dialect_ok = false } in
  let re s = let n = String.length s and m = String.length text in let rec go i = i + n <= m && (String.sub text i n = s || go (i+1)) in go 0 in
  (not ok) && re "(merlin_reader fur)" && re "(dialect"

(* What dune would not say of an app: its server is built and shows nothing. *)
let of_the_app ~root folder =
  let read file = try Fur_tools.Files.read file with Sys_error _ -> "" in
  let both_sides = contains_sub (plain (read (Filename.concat root "dune-workspace"))) "(name browser)" in
  let shown = List.concat_map (fun (endpoint : Fennec_routes.Endpoints.t) -> endpoint.apps) (Fennec_routes.Endpoints.read (read (Filename.concat folder "server.ml"))) in
  let unseen (app : Fennec_layout.Model.app) =
    if List.mem app.name shown then None
    else Some (Printf.sprintf "web/apps/%s: server.ml shows it nowhere. It goes into the list of an endpoint: Fennec.endpoint \"%s\" [ Routes.%s ]" app.name app.name app.name)
  in
  (if both_sides then []
   else [ Printf.sprintf "%s/dune-workspace has no context for the browser, so there are no scripts and no styles. This belongs there:\n%s" root workspace ])
  @ match Fennec_layout.Model.read folder with model -> List.filter_map unseen model.apps | exception Failure why -> [ why ]

let%test "an app that nobody shows, a workspace without the browser and a file in the wrong place are told" =
  let layout = ("web/apps/main/layout.mlx", "let view = <main>{outlet ()}</main>") in
  let told files = Hunt_unit.with_files files @@ fun root -> String.concat "\n" (of_the_app ~root root) in
  let workspace = ("dune-workspace", workspace) and server = ("server.ml", {|let () = Fennec.serve [ Fennec.endpoint "web" [ Routes.desk; Routes.main ] ]|}) in
  told [ layout; workspace; server ] = ""
  && Hunt_unit.contains (told [ layout; workspace; ("server.ml", "(* Routes.main *)") ]) {|Fennec.endpoint "main" [ Routes.main ]|}
  && Hunt_unit.contains (told [ layout; server ]) "no context for the browser"
  && Hunt_unit.contains (told [ layout; workspace; server; ("web/apps/shop/index.mlx", "") ]) "an app has a layout.mlx"

(* ── IO: probes ──────────────────────────────────────────────────────────────────────────────────
   `command -v NAME` via /bin/sh: POSIX, honours the inherited PATH exactly as the dialect's spawn of
   the preprocessor does, and never executes the tool. Redirect its output so nothing leaks to our stdout. *)
let which (name : string) : bool =
  (* guard the name (only our fixed literals reach here, but stay safe) *)
  let safe = String.for_all (fun c -> (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') || c = '-' || c = '_' || c = '.') name in
  if not safe then false
  else
    let cmd = Printf.sprintf "command -v %s >/dev/null 2>&1" name in
    match Unix.system cmd with Unix.WEXITED 0 -> true | _ -> false

(* find the nearest dune-project from [dir] upward (the project we'd build from) *)
let rec find_dune_project dir =
  let candidate = Filename.concat dir "dune-project" in
  if Sys.file_exists candidate then Some candidate
  else
    let parent = Filename.dirname dir in
    if parent = dir then None else find_dune_project parent

let read_file path = try In_channel.with_open_bin path In_channel.input_all with _ -> ""

(* [fur] comes with fennec. The reader needs no [ocamlmerlin-mlx], but asks it if it is there. *)
let probe_tools () : tool list =
  let fennec = "opam install fennec" in
  [ { name = "fennec"; required = true; purpose = "bundles, styles and this command"; found = which "fennec"; remedy = fennec };
    { name = "fur"; required = true; purpose = "reads .mlx in a build"; found = which "fur"; remedy = fennec };
    { name = "ocamlmerlin-fur"; required = true; purpose = "reads .mlx in an editor"; found = which "ocamlmerlin-fur"; remedy = fennec };
    { name = "ocamlmerlin-mlx"; required = false;
      purpose = "OPTIONAL: an editor still knows the rest of a .mlx that is broken";
      found = which "ocamlmerlin-mlx";
      remedy = "opam install ocamlmerlin-mlx, for what stands around a mistake while you type" };
    { name = "node"; required = false;
      purpose = "JS runtime esbuild can use for npm deps";
      found = which "node";
      remedy = "install Node.js (https://nodejs.org) — only needed if your bundle imports npm packages" } ]

let run () : int =
  let tty = Tty.detect () in
  let tools = probe_tools () in
  let dune_project = find_dune_project (Sys.getcwd ()) in
  let dialect_ok = match dune_project with Some p -> text_declares_dialect (read_file p) | None -> false in
  let project = { dune_project; dialect_ok } in
  let text, all_ok = render tty ~tools ~project in
  print_string text;
  let of_the_app =
    match Option.map Filename.dirname dune_project with
    | Some folder when Sys.file_exists (Filename.concat folder "server.ml") && Sys.file_exists (Filename.concat folder "web/apps") ->
      of_the_app ~root:(Option.value (Build_dir.workspace_root folder) ~default:folder) folder
    | _ -> []
  in
  if of_the_app <> [] then Printf.printf "\n%s\n" (Tty.sgr tty "1" "this app:");
  List.iter (fun what -> Printf.printf "  %s %s\n" (Tty.sgr tty "31" "✗") (String.concat "\n    " (String.split_on_char '\n' what))) of_the_app;
  flush stdout;
  if all_ok && of_the_app = [] then 0 else 1
