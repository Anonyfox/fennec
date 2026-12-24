(* A field in a query keeps the place where it is written, so that the compiler marks the one name that the model does not
   have, and not the whole query. *)

open Ppxlib

let source =
  {|
let a = [%q one = 1 && (has two "x" || inner.three < 2) && List.mem four [ 4 ]]
let b = [%sort five desc, six]
let c = [%set seven = 7; inner.eight = 8]
let d = [%index unique nine; (ten, desc eleven)]
let e = [%fields twelve; author / thirteen; slice fourteen 3]
|}

let () =
  Driver.register_transformation "queries" ~rules:Sift_mongo_ppx_rules.rules;
  let written loc = String.sub source loc.loc_start.pos_cnum (loc.loc_end.pos_cnum - loc.loc_start.pos_cnum) in
  let seen = ref [] in
  let collect =
    object
      inherit Ast_traverse.iter as super

      method! longident_loc id =
        (match id.txt with
         | Ldot (path, name) when List.hd (Longident.flatten_exn path) = "Fields" -> seen := (name, written id.loc) :: !seen
         | _ -> ());
        super#longident_loc id
    end
  in
  collect#structure (Driver.map_structure (Parse.implementation (Lexing.from_string source)));
  let wrong = List.filter (fun (name, place) -> name <> place) !seen in
  List.iter (fun (name, place) -> Printf.printf "%s is told at %S\n" name place) wrong;
  let names = List.sort_uniq String.compare (List.map fst !seen) in
  assert (wrong = [] && List.length names = 16);
  print_endline "every field of a query keeps its place: OK"
