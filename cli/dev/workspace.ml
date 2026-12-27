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
