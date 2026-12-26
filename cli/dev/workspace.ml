open Csexp

(* It is asked in a folder of its own, where nothing is built. What it names there is built in dune's. *)
let rec as_built ~prefix = function
  | List all -> List (List.map (as_built ~prefix) all)
  | Atom path when String.starts_with ~prefix path ->
    let known = String.length prefix in
    Atom ("_build/default/" ^ String.sub path known (String.length path - known))
  | other -> other

let%test "what dune names in the folder that it is asked in is where it gets built" =
  as_built ~prefix:"/ws/_build/describe.noindex/default/" (List [ Atom "impl"; Atom "/ws/_build/describe.noindex/default/web/a.ml"; Atom "/ws/x" ])
  = List [ Atom "impl"; Atom "_build/default/web/a.ml"; Atom "/ws/x" ]

let describe () =
  Result.bind (Build_dir.here ()) @@ fun root ->
  let described = Build_dir.ask ~root [ "workspace" ] in
  (* separate "dune itself failed" (a dune file with a mistake, no dune) from "dune ran but we couldn't
     parse it" (a dune version whose `describe` shape we don't understand) — the fixes differ. *)
  if not (Command.succeeded described) then Error ("dune could not read this project (`dune describe`):\n\n" ^ String.trim described.err)
  else match parse described.out with
    | workspace -> Ok (as_built ~prefix:(Build_dir.describe_prefix ~root) workspace)
    | exception Failure _ -> Error "could not parse `dune describe` output — unsupported dune version?"

(* Dune knows which inline runners exist even before their first build. *)
let inline_test_libraries = function
  | List tests -> List.filter_map (fun test ->
      match field "enabled" test, field "name" test, field "source_dir" test, field "target" test with
      | Some (Atom "true"), Some (Atom lib), Some (Atom dir), Some (Atom alias)
        when String.starts_with ~prefix:"@" alias &&
             Filename.basename (String.sub alias 1 (String.length alias - 1)) = "runtest-" ^ lib ->
        Some (dir, lib)
      | _ -> None) tests
  | _ -> []

let%test "inline runner discovery excludes disabled and conventional tests" =
  let entry enabled target = List [List [Atom "enabled"; Atom enabled]; List [Atom "name"; Atom "cards"];
    List [Atom "source_dir"; Atom "web"]; List [Atom "target"; Atom target]] in
  inline_test_libraries (List [entry "true" "@web/runtest-cards"; entry "false" "@web/runtest-cards";
    entry "true" "_build/default/web/cards.exe"]) = ["web","cards"]

(* in the describe dir: lock-free while the dev loop's watch runs (runners are re-discovered when a
   library joins the graph) *)
let describe_tests ~root = Build_dir.describe [ "tests"; "--root"; root ]

let inline_tests_of (described : Command.ended) =
  if Command.succeeded described then try Some (inline_test_libraries (parse described.out)) with Failure _ -> None else None

let inline_tests ~root = inline_tests_of (Build_dir.ask ~root [ "tests"; "--root"; root ])
