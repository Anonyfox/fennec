type t = {
  path : string;
  line : int;
  digest : string option;
  generated : bool;
}

let make ?digest ?(generated = false) ~path ~line () = { path; line; digest; generated }

let compare a b =
  match compare a.path b.path with
  | 0 -> compare a.line b.line
  | n -> n

let to_string t =
  let suffix = if t.generated then " generated" else "" in
  Printf.sprintf "%s:%d%s" t.path t.line suffix

let%test "source refs render path and line" =
  to_string (make ~path:"a.ml" ~line:3 ()) = "a.ml:3"

(* a test file: one in a test folder ([test/], [tests/], [browser_test/]) or named
   [*_test.ml] — never an implementation that merely starts with "test" ([cli/dev/test_worker.ml]) *)
let is_test_path rel_path =
  let segments = String.split_on_char '/' rel_path in
  let dirs = match List.rev segments with _ :: d -> d | [] -> [] in
  let test_dir d = d = "test" || d = "tests" || String.starts_with ~prefix:"test_" d || Filename.check_suffix d "_test" in
  List.exists test_dir dirs || Filename.check_suffix rel_path "_test.ml"

let%test "test files are told by their folder or their name" =
  is_test_path "fennec/pulse/app/test/test_collection.ml" && is_test_path "fennec/ddp/test/test_ddp.ml"
  && is_test_path "examples/site/test/http/greet_test.ml" && is_test_path "examples/shop/web/cart_test.ml"
  && (not (is_test_path "cli/dev/test_worker.ml")) && not (is_test_path "fennec/pulse/app/fennec_pulse_app.ml")

let to_yojson t =
  `Assoc
    [
      ("path", `String t.path);
      ("line", `Int t.line);
      ("generated", `Bool t.generated);
      ("digest", match t.digest with Some d -> `String d | None -> `Null);
    ]

let of_yojson = function
  | `Assoc fields ->
    let find name = List.assoc_opt name fields in
    let path = match find "path" with Some (`String s) -> s | _ -> "" in
    let line = match find "line" with Some (`Int n) -> n | _ -> 1 in
    let generated = match find "generated" with Some (`Bool b) -> b | _ -> false in
    let digest = match find "digest" with Some (`String s) -> Some s | _ -> None in
    { path; line; digest; generated }
  | _ -> { path = ""; line = 1; digest = None; generated = false }
