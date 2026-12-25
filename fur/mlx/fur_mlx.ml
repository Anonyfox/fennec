module Surface = Surface
module Positions = Positions

(* the parser makes the tree of OCaml 5.1, whatever compiler reads it *)
module Of_this_compiler = Ppxlib_ast.Convert (Ppxlib_ast__Versions.OCaml_501) (Ppxlib_ast.Compiler_version)

let told_of ?file positions =
  let place (p : Lexing.position) =
    let p = Positions.in_source positions p in
    match file with Some pos_fname -> { p with pos_fname } | None -> p
  in
  fun (l : Location.t) -> { l with loc_start = place l.loc_start; loc_end = place l.loc_end }

let in_source positions = { Ast_mapper.default_mapper with location = (fun _ place -> told_of positions place) }

let parse ~file source =
  let text, positions = Surface.read source in
  let lexbuf = Lexing.from_string text in
  Lexing.set_filename lexbuf file;
  match Fur_mlx_parser.Parse.implementation lexbuf with
  | tree ->
    let tree = Of_this_compiler.copy_structure tree in
    let mapper = in_source positions in
    Ok (if Positions.is_unchanged positions then tree else mapper.structure mapper tree)
  | exception wrong -> (
    match Location.error_of_exn wrong with
    | Some (`Ok (report : Location.report)) ->
      let message (m : Location.msg) = { m with loc = told_of ~file positions m.loc } in
      Error { report with main = message report.main; sub = List.map message report.sub }
    | _ -> raise wrong)

(* A copy that dune makes with [copy_files#] says in its first line of what: [# 1 "web/components/card.mlx"]. Everything is told
   of that file, and the line is none of its. *)
let authored ~file source =
  match String.index_opt source '\n' with
  | Some rest when source.[0] = '#' -> (
    match Scanf.sscanf (String.sub source 0 rest) "# 1 %S%!" Fun.id with
    | file -> (file, String.sub source (rest + 1) (String.length source - rest - 1))
    | exception _ -> (file, source))
  | _ -> (file, source)

let preprocess path =
  let file, source = authored ~file:path (In_channel.with_open_bin path In_channel.input_all) in
  match parse ~file source with
  | Ok tree ->
    set_binary_mode_out stdout true;
    output_string stdout Config.ast_impl_magic_number;
    output_value stdout path;
    output_value stdout tree;
    0
  | Error report ->
    Format.eprintf "%a@." Location.print_report report;
    1
