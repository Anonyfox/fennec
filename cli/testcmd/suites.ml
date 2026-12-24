(* Discover + build the suite executables for a cut, by convention.

   Suites live at [<app>/test/<cut>/*_test.ml] — the [_test] suffix is what makes a module a suite.
   Any other module in the folder (a shared [form.ml] / [board.ml] of moves every suite makes) is a
   helper compiled into the same runner, never booted as a suite of its own; [run.ml] is the runner. We glob the sources (so there's no list to
   maintain), build them with one `dune build` (fennec is the sole dune-aware process — no
   nested watcher, no lock deadlock), and resolve each to its built artifact.

   The path logic (the app below the root, the _build artifact location) is pure and unit-tested;
   only the readdir + the dune invocation touch the world. *)

type t = {
  name : string;    (* suite name = source basename without .ml *)
  target : string;  (* dune build target, root-relative (e.g. "examples/site/test/http/checkout.exe") *)
  exe : string;     (* absolute path to the built artifact *)
}

(* the app's folder expressed relative to the workspace root ("" when they are the same) *)
let relativize ~root app =
  let above = Filename.concat root "" in
  if String.starts_with ~prefix:above app then String.sub app (String.length above) (String.length app - String.length above) else ""

(* the built artifact: <build-context>/<reldir>/<dir>/<name>.exe (skipping empty parts). The build
   context dir comes from {!Fennec_dev.Build_dir} — the one CLI-wide build-layout authority — so
   `fennec test` and `fennec dev` agree on paths. `fennec test` always sees the default `_build/default`
   (only `fennec dev` opts into `fastdev`), which is also why the two can run in parallel: disjoint dirs,
   disjoint dune locks. *)
let exe_path ~root ~reldir ~dir ~name =
  let parts = List.filter (fun s -> s <> "") [ reldir; dir; name ^ ".exe" ] in
  Filename.concat (Fennec_dev.Build_dir.context_dir ~root) (String.concat "/" parts)

(* the dune build target, ROOT-relative (fennec builds after chdir'ing to the workspace root,
   so a target must be relative to root) *)
let build_target ~reldir ~dir ~name =
  String.concat "/" (List.filter (fun s -> s <> "") [ reldir; dir; name ^ ".exe" ])

(* ──── tests ──── *)

let%test "an app is named by where it is below the root, and not at all where it is the root" =
  relativize ~root:"/r" "/r/examples/site" = "examples/site" && relativize ~root:"/r" "/r" = ""

let%test "exe path at root" =
  exe_path ~root:"/r" ~reldir:"" ~dir:"test/http" ~name:"checkout"
  = "/r/_build/default/test/http/checkout.exe"

let%test "exe path in a subdir" =
  exe_path ~root:"/r" ~reldir:"examples/site" ~dir:"test/browser" ~name:"cart"
  = "/r/_build/default/examples/site/test/browser/cart.exe"

let%test "build target at root" =
  build_target ~reldir:"" ~dir:"test/http" ~name:"checkout"
  = "test/http/checkout.exe"

let%test "build target in a subdir" =
  build_target ~reldir:"examples/site" ~dir:"test/http" ~name:"smoke"
  = "examples/site/test/http/smoke.exe"

(* a suite is a [*_test.ml]; the runner [run.ml] and shared helpers are not *)
let is_suite f = Filename.check_suffix f "_test.ml"

let%test "a suite is a *_test.ml; the runner and helpers are not" =
  is_suite "checkout_test.ml" && (not (is_suite "run.ml")) && (not (is_suite "form.ml"))
  && (not (is_suite "checkout_test.mli")) && not (is_suite "_test.ml.bak")

(* discover the suites in [<app>/<dir>] (sorted, deterministic); [] if the dir is absent *)
let discover ~root ~app ~dir : t list =
  let src_dir = Filename.concat app dir in
  if not (try Sys.is_directory src_dir with Sys_error _ -> false) then []
  else
    let reldir = relativize ~root app in
    Sys.readdir src_dir |> Array.to_list
    |> List.filter is_suite
    |> List.sort compare
    |> List.map (fun f ->
           let name = Filename.chop_suffix f ".ml" in
           { name; target = build_target ~reldir ~dir ~name; exe = exe_path ~root ~reldir ~dir ~name })

(* build the suite artifacts in one dune invocation; dune's errors surface to the user *)
let build (suites : t list) : (unit, string) result =
  if suites = [] then Ok ()
  else
    let cmd = "dune build " ^ String.concat " " (List.map (fun s -> Filename.quote s.target) suites) in
    match Sys.command cmd with
    | 0 -> Ok ()
    | n -> Error (Printf.sprintf "`dune build` failed (exit %d) — see the errors above" n)
