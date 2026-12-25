(* The reader of mlx itself, [ocamlmerlin-mlx], can read a file that is broken in the middle of an edit. If it is installed, it
   gets the text as our parser would, and what it answers is told of the places in the file. Without it, our parser reads the
   file, and a broken one is the one mistake that it has. *)

open Extend_protocol
module Surface = Fur_mlx.Surface
module Positions = Fur_mlx.Positions

type file = { path : string; source : string; positions : Positions.t }

let mlx = lazy (match Extend_driver.run "mlx" with driver -> Some driver | exception _ -> None)
let ask request = Option.map (fun mlx -> Extend_driver.reader mlx request) (Lazy.force mlx)

let load ({ path; text = source; _ } as buffer : Reader.buffer) =
  let text, positions = Surface.read source in
  ignore (ask (Req_load { buffer with text }));
  { path; source; positions }

let mistake message place =
  let extension = Extend_helper.syntax_error message place in
  Reader.Structure [ Ast_helper.Str.eval ~loc:place (Ast_helper.Exp.extension ~loc:place extension) ]

let read { path; source; _ } =
  match Fur_mlx.parse ~file:path source with
  | Ok tree -> Reader.Structure tree
  | Error report ->
    let message = Format.asprintf "%a" Location.print_report { report with main = { report.main with loc = Location.none }; sub = [] } in
    mistake (String.trim message) report.main.loc

let in_source file (tree : Reader.parsetree) : Reader.parsetree =
  if Positions.is_unchanged file.positions then tree
  else
    let mapper = Fur_mlx.in_source file.positions in
    match tree with Structure s -> Structure (mapper.structure mapper s) | Signature s -> Signature (mapper.signature mapper s)

module Mlx : Reader.V0 = struct
  type t = file

  let load = load
  let parse file = match ask Req_parse with Some (Res_parse tree) -> in_source file tree | _ -> read file

  let for_completion file place =
    match ask (Req_parse_for_completion (Positions.as_read file.positions place)) with
    | Some (Res_parse_for_completion (info, tree)) -> (info, in_source file tree)
    | _ -> ({ Reader.complete_labels = true }, read file)

  (* an expression that is typed into the editor, and stands in no file *)
  let parse_line _ place line =
    match ask (Req_parse_line (place, line)) with
    | Some (Res_parse tree) -> tree
    | _ -> (
      match Parse.expression (Lexing.from_string line) with
      | expression -> Structure [ Ast_helper.Str.eval expression ]
      | exception _ -> mistake "Syntax error" Location.none)

  let ident_at file place =
    let mapper = Fur_mlx.in_source file.positions in
    match ask (Req_get_ident_at (Positions.as_read file.positions place)) with
    | Some (Res_get_ident_at names) -> List.map (fun (name : _ Location.loc) -> { name with loc = mapper.location mapper name.loc }) names
    | _ -> []

  let print_outcome out tree =
    match ask (Req_print_outcome [ tree ]) with
    | Some (Res_print_outcome [ text ]) -> Format.pp_print_string out text
    | _ -> Extend_helper.print_outcome_using_oprint out tree

  let pretty_print out tree =
    match ask (Req_pretty_print tree) with Some (Res_pretty_print text) -> Format.pp_print_string out text | _ -> ()
end

let main () =
  set_binary_mode_in stdin true;
  set_binary_mode_out stdout true;
  Extend_main.extension_main ~reader:(Extend_main.Reader.make_v0 (module Mlx)) (Extend_main.Description.make_v0 ~name:"fur" ~version:"1")
