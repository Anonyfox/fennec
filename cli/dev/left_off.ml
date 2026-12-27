(* See left_off.mli. *)

module Side = Fennec_loop.Side

type look = float * int * int
type t = { files : (string * look) list; foundation : string list; rules : string }

(* as it is written: with what tells that nobody else has built there, and that nothing below the app is another one *)
type kept = { these : t; stamps : (float * int) list }

let place ~root = Build_dir.in_build_root ~root ".fennec-left-off"

(* It is read by the program that wrote it, or not at all: another one may have another idea of what is in it. *)
let written_by ~folder =
  let of_program = let time, number = Side.stamp Sys.executable_name in Printf.sprintf "%h %d" time number in
  let of_environment name = name ^ "=" ^ Option.value (Sys.getenv_opt name) ~default:"" in
  let all = Sys.executable_name :: of_program :: folder :: Build_dir.profile () :: List.map of_environment [ "PATH"; "OCAMLPATH"; "OCAMLFIND_CONF"; "OCAMLPARAM"; "OPAM_SWITCH_PREFIX"; "CAML_LD_LIBRARY_PATH" ] in
  Digest.to_hex (Digest.string (String.concat "\n" all))

(* dune writes down what it has built whenever it ends *)
let stamps ~root ~folder these =
  List.map Side.stamp (Build_dir.dune_record ~root :: Filename.concat (Filename.concat root folder) App_dune.path :: these.foundation)

let keep ~root ~folder these =
  let text = Marshal.to_string { these; stamps = stamps ~root ~folder these } [] in
  Side.write (place ~root) (String.concat "\n" [ written_by ~folder; Digest.to_hex (Digest.string text); text ])

let read ~root ~folder =
  match In_channel.with_open_bin (place ~root) In_channel.input_all with
  | exception Sys_error _ -> None
  | said -> (
    match String.split_on_char '\n' (String.sub said 0 (min 66 (String.length said))) with
    | by :: digest :: _ when String.length said > 66 && by = written_by ~folder ->
      let text = String.sub said 66 (String.length said - 66) in
      if Digest.to_hex (Digest.string text) = digest then Some (Marshal.from_string text 0 : kept) else None
    | _ -> None)

(* [None] when one has come or gone: which modules there are is dune's to say *)
let others ~before ~now =
  let looks = Hashtbl.create 1024 in
  List.iter (fun (file, look) -> Hashtbl.replace looks file look) before;
  let is_there (file, _) = Hashtbl.mem looks file in
  if List.compare_lengths before now <> 0 || not (List.for_all is_there now) then None
  else
    let others = List.filter_map (fun (file, look) -> if Hashtbl.find looks file = look then None else Some file) now in
    if List.exists Fennec_loop.Warm.says_how others then None else Some others

let%test_unit "what was saved while nobody looked, unless it is dune's to say what it comes to" =
  let look n = (float n, n, n) in
  let before = [ ("dune", look 1); ("web/a.mlx", look 2); ("web/b.mlx", look 3) ] in
  let after now = others ~before ~now in
  let is what expected now = Hunt_unit.check what (after now = expected) in
  is "nothing" (Some []) before;
  is "another order is nothing" (Some []) (List.rev before);
  is "one" (Some [ "web/b.mlx" ]) [ ("dune", look 1); ("web/a.mlx", look 2); ("web/b.mlx", look 4) ];
  is "a new one" None (("web/c.mlx", look 9) :: before);
  is "one is gone" None (List.tl before);
  is "one has another name" None [ ("dune", look 1); ("web/a.mlx", look 2); ("web/c.mlx", look 3) ];
  is "how it is built" None [ ("dune", look 5); ("web/a.mlx", look 2); ("web/b.mlx", look 3) ]

let find ~root ~folder ~files =
  match read ~root ~folder with
  | Some { these; stamps = were } when stamps ~root ~folder these = were -> Option.map (fun others -> (these.rules, others)) (others ~before:these.files ~now:files)
  | _ -> None

let%test_unit "nobody goes on from what may be otherwise [budget 1s: files]" =
  Hunt_unit.with_files [ ("dune-project", ""); ("ocamlc", "one") ] (fun root ->
      let record = Build_dir.dune_record ~root and compiler = Filename.concat root "ocamlc" in
      Side.write record "built";
      let files = [ ("web/a.mlx", (1., 1, 1)) ] in
      let these = { files; foundation = [ compiler ]; rules = "(rules)" } in
      let found ?(folder = ".") () = find ~root ~folder ~files in
      let is what expected got = Hunt_unit.check what (got = expected) in
      is "nothing is kept" None (found ());
      keep ~root ~folder:"." these;
      is "as it was" (Some ("(rules)", [])) (found ());
      is "another app of the project" None (found ~folder:"shop" ());
      Side.write record "built by another one";
      is "somebody else has built there" None (found ());
      keep ~root ~folder:"." these;
      Side.write compiler "two";
      is "another compiler" None (found ());
      keep ~root ~folder:"." these;
      let whole = In_channel.with_open_bin (place ~root) In_channel.input_all in
      Side.write (place ~root) (String.sub whole 0 (String.length whole - 3));
      is "half of it" None (found ()))
