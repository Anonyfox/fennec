open Ppxlib

let is_test item =
  match item.pstr_desc with
  | Pstr_extension (({ txt = "test" | "test_unit" | "prop" | "golden" | "http" | "browser" | "system" | "fixture"; _ }, _), _) -> true
  | _ -> false

let without_tests =
  object
    inherit Ast_traverse.map as super
    method! structure items = super#structure (List.filter (fun item -> not (is_test item)) items)
  end

let () = Driver.register_transformation "untested" ~impl:without_tests#structure
