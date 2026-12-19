(* Inline unit tests — the third hunt layer.

   Mirrors Http's output style (same caps/color/glyph, same check-per-line format) so the
   three layers look and feel like one tool. The registry is a global mutable list; tests
   register as module-init side effects and run in registration order (reversed at run-time
   since prepend is O(1)). Thread-safety is not required — one runner per library, sequential. *)

(* ═══════════════════════════════════════════════════════════════════════════════════════ *)
(*  Capabilities (self-contained — no dep on the main hunt library)                       *)
(* ═══════════════════════════════════════════════════════════════════════════════════════ *)

let getenv k = match Sys.getenv_opt k with Some "" | None -> None | s -> s
let truthy = function Some v -> v <> "0" && String.lowercase_ascii v <> "false" | None -> false

type caps = { color : bool; unicode : bool }

let detect_caps () : caps =
  let isatty = try Unix.isatty Unix.stdout with _ -> false in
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
  let dir = Filename.basename (Filename.dirname file) and suffix = ".inline-tests" in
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

let run ?library ?(roots = []) () =
  (* A test run is a DEVELOPMENT context, never production — declare it once, before any test body
     runs. The framework decides dev-vs-prod from how the binary was built (Paw.Dev_proto.is_dev), but
     a test runner can be NATIVE just like a release, so the build alone can't tell them apart; this is
     the robust signal that it can't (the runtime that runs the tests sets it, independent of the
     runner's name or backend). We never override an explicit FENNEC_ENV — a test that wants to exercise
     production behaviour sets it itself. ([FENNEC_ENV] is the framework's env name; hard-coded here so
     this minimal runtime keeps its dependency-free footprint.) *)
  (match Sys.getenv_opt "FENNEC_ENV" with Some s when s <> "" -> () | _ -> Unix.putenv "FENNEC_ENV" "development");
  let tests = List.rev !registered |> List.filter (fun (e : entry) -> owned_by ~library ~roots e) in
  let n = List.length tests in
  let passed = ref 0 and failed = ref 0 and skipped = ref 0 in
  List.iter (fun (e : entry) ->
    if not (selected e.name) then (
      incr skipped;
      Printf.printf "  %s  %s\n%!" (color "2" (glyph "–" "-")) (color "2" (e.name ^ " (skipped)")))
    else begin
      let t0 = Unix.gettimeofday () in
      match e.body () with
      | () ->
        let ms = (Unix.gettimeofday () -. t0) *. 1000.0 in
        incr passed;
        Printf.printf "  %s  %s %s%s\n%!" (color "32" (glyph "✓" "ok")) e.name
          (color "2" (Printf.sprintf "(%.0fms)" ms)) (loc_str e)
      | exception (Check_failed msg) ->
        let ms = (Unix.gettimeofday () -. t0) *. 1000.0 in
        incr failed;
        Printf.printf "  %s  %s %s%s\n%!" (color "31" (glyph "✗" "FAIL")) e.name
          (color "2" (Printf.sprintf "(%.0fms)" ms)) (loc_str e);
        String.split_on_char '\n' msg |> List.iter (fun line -> Printf.printf "     %s\n%!" line)
      | exception exn ->
        let ms = (Unix.gettimeofday () -. t0) *. 1000.0 in
        incr failed;
        Printf.printf "  %s  %s %s%s\n%!" (color "31" (glyph "✗" "FAIL")) e.name
          (color "2" (Printf.sprintf "(%.0fms)" ms)) (loc_str e);
        let detail = match exn with Failure m -> m | other -> Printexc.to_string other in
        String.split_on_char '\n' detail |> List.iter (fun line -> Printf.printf "     %s\n%!" line)
    end)
    tests;
  let skip_note = if !skipped > 0 then Printf.sprintf " (%d skipped)" !skipped else "" in
  Printf.printf "\n";
  if !failed > 0 then
    Printf.printf "  %s%s\n%!" (color "31" (Printf.sprintf "%d of %d tests failed" !failed n)) (color "2" skip_note)
  else
    Printf.printf "  %s%s\n%!" (color "32" (Printf.sprintf "%d tests passed" !passed)) (color "2" skip_note);
  if !failed > 0 then 1 else 0
