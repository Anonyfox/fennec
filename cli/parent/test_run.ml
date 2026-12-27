type runner = string
type t = { fork : Forks.fork; heard : Buffer.t }
type result = { passed : int; failed : int; said : string; does_not_fit : bool }

let runner ~ocamlc ~folder ~packages =
  match List.find_opt (fun file -> Filename.basename file = "hunt_unit.cma") packages with
  | None -> Ok None
  | Some hunt ->
    let of_ = Digest.to_hex (Digest.file hunt) in
    Result.map Option.some (Fennec_carried.make ~compiler:ocamlc ~folder ~of_ ~into:"fennec_tests.cmo" [ ("fennec_tests.ml", Carried.tests) ] [ "-I"; Filename.dirname hunt; "-c" ])

(* Nobody else's tests are measured at the same time, so hunt need not ask; and one that hangs is told soon. *)
let settings = ("HUNT_TIMING_LOCK", "off") :: (if Sys.getenv_opt "HUNT_LIMIT_S" = None then [ ("HUNT_LIMIT_S", "10") ] else [])

let start parent runner ~folder ~files ~only ~libraries =
  let lines = String.concat "\n" in
  let of_ = lines (List.map (fun (name, folder) -> name ^ " " ^ folder) libraries) in
  { fork = Forks.fork parent ~folder ~settings:(("FENNEC_TESTS_IN", lines only) :: ("FENNEC_TESTS_OF", of_) :: settings) (files @ [ runner ]); heard = Buffer.create 256 }

let stop t = Forks.stop t.fork

let without_colours text =
  let out = Buffer.create (String.length text) in
  let rec go i in_colour =
    if i < String.length text then
      match text.[i] with
      | '\027' -> go (i + 1) true
      | 'm' when in_colour -> go (i + 1) false
      | c -> if not in_colour then Buffer.add_char out c; go (i + 1) in_colour
  in
  go 0 false;
  Buffer.contents out

(* "12 tests passed in 3 ms", "1 of 12 tests failed in 3 ms", a line for each library *)
let counted said =
  let count (passed, failed) line =
    match List.filter (( <> ) "") (String.split_on_char ' ' line) with
    | n :: ("test" | "tests") :: "passed" :: _ when int_of_string_opt n <> None -> (passed + int_of_string n, failed)
    | n :: "of" :: all :: ("test" | "tests") :: "failed" :: _ when int_of_string_opt n <> None && int_of_string_opt all <> None -> (passed + int_of_string all - int_of_string n, failed + int_of_string n)
    | _ -> (passed, failed)
  in
  List.fold_left count (0, 0) (String.split_on_char '\n' (without_colours said))

let result t =
  Buffer.add_string t.heard (Forks.said t.fork);
  Option.map
    (fun status ->
      Buffer.add_string t.heard (Forks.said t.fork);
      let said = Buffer.contents t.heard in
      let passed, failed = counted said in
      (* a module that raises when it is loaded has failed as well *)
      { passed; failed = (if status = Unix.WEXITED 0 then failed else max 1 failed); said; does_not_fit = Forks.does_not_fit status })
    (Forks.status t.fork)

let%test "what hunt says, of several libraries" =
  counted "  \027[32m12 tests passed\027[0m in 3.1 ms\n\n  2 of 5 tests failed in 1 ms · slowest a\n  1 test passed in 1 ms\n" = (16, 2) && counted "Fatal error: exception Not_found\n" = (0, 0)
