type stamp = float * int
type t = { memory : string; known : (string, stamp * string list) Hashtbl.t }

let ( / ) = Filename.concat
let stamp file = match Unix.stat file with { st_mtime; st_ino; _ } -> (st_mtime, st_ino) | exception Unix.Unix_error _ -> (0., 0)
let words text = List.filter (( <> ) "") (String.split_on_char ' ' text)

(* web/a.mlx.pp.ml: Card Fur *)
let named line = Option.map (fun i -> (String.sub line 0 i, words (String.sub line (i + 1) (String.length line - i - 1)))) (String.index_opt line ':')

let in_line line = Option.fold ~none:[] ~some:snd (named (String.trim line))

let line_of (file, ((time, number), names)) = Printf.sprintf "%h %d %s: %s\n" time number file (String.concat " " names)

let of_line line =
  match String.split_on_char ' ' line with
  | time :: number :: rest -> (
    match (float_of_string_opt time, int_of_string_opt number, named (String.concat " " rest)) with
    | Some time, Some number, Some (file, names) -> Some (file, ((time, number), names))
    | _ -> None)
  | _ -> None

let create memory =
  let lines = try In_channel.with_open_bin memory In_channel.input_lines with Sys_error _ -> [] in
  { memory; known = Hashtbl.of_seq (Seq.filter_map of_line (List.to_seq lines)) }

let remember t =
  let making = t.memory ^ ".new" in
  Out_channel.with_open_bin making (fun out -> Hashtbl.iter (fun file known -> output_string out (line_of (file, known))) t.known);
  Sys.rename making t.memory

(* several at once, each with its share *)
let ask t ~ocamldep ~folder files =
  let share = max 50 (Int.div (List.length files + 3) 4) in
  let rec shares = function [] -> [] | files -> List.filteri (fun i _ -> i < share) files :: shares (List.filteri (fun i _ -> i >= share) files) in
  let start i files =
    let output = Printf.sprintf "%s.%d" t.memory i in
    (output, Spawn.start ~folder ~settings:[] ~output (ocamldep :: "-modules" :: files))
  in
  let hear (output, (it : Spawn.t)) =
    let wrong = In_channel.input_all (Unix.in_channel_of_descr it.ear) in
    Unix.close it.ear;
    let status = Spawn.reap it in
    let said = try In_channel.with_open_bin output In_channel.input_lines with Sys_error _ -> [] in
    (try Sys.remove output with Sys_error _ -> ());
    (status, wrong, said)
  in
  let heard = List.map hear (List.mapi start (shares files)) in
  List.iter (fun (status, wrong, _) -> if status <> Unix.WEXITED 0 then failwith (ocamldep ^ ": " ^ wrong)) heard;
  List.concat_map (fun (_, _, said) -> List.filter_map named said) heard

let learn t ~ocamldep ~folder files =
  let is_new file = let now = stamp (folder / file) in match Hashtbl.find_opt t.known file with Some (was, _) when was = now -> None | _ -> Some (file, now) in
  let news = List.filter_map is_new files in
  let there = Hashtbl.create 256 in
  List.iter (fun file -> Hashtbl.replace there file ()) files;
  let gone = List.filter (fun file -> not (Hashtbl.mem there file)) (List.of_seq (Hashtbl.to_seq_keys t.known)) in
  if news <> [] || gone <> [] then begin
    List.iter (Hashtbl.remove t.known) gone;
    let stamps = Hashtbl.of_seq (List.to_seq news) in
    List.iter (fun (file, names) -> Option.iter (fun stamp -> Hashtbl.replace t.known file (stamp, names)) (Hashtbl.find_opt stamps file)) (ask t ~ocamldep ~folder (List.map fst news));
    remember t
  end

let said t file = Option.map snd (Hashtbl.find_opt t.known file)

let%test_unit "each file is asked about once, also after a start, and again when it is another one [budget 1s: starts programs]" =
  let ocamldep = "#!/bin/sh\nshift\nfor file; do echo $file >> asked; [ $file = broken.ml ] && { echo unreadable >&2; exit 2; }; echo \"$file: $(cat $file)\"; done\n" in
  Hunt_unit.with_files [ ("ocamldep", ocamldep); ("a.pp.ml", "Card Fur"); ("b.pp.mli", ""); ("broken.ml", "") ] @@ fun folder ->
  let program = folder / "ocamldep" in
  Unix.chmod program 0o755;
  let asked () = let file = folder / "asked" in let said = try In_channel.with_open_bin file In_channel.input_all with Sys_error _ -> "" in (try Sys.remove file with Sys_error _ -> ()); words (String.map (function '\n' -> ' ' | c -> c) said) in
  let start () = create (folder / "names") in
  let learn t = learn t ~ocamldep:program ~folder in
  let both = [ "a.pp.ml"; "b.pp.mli" ] in
  let t = start () in
  learn t both;
  Hunt_unit.check "what they name" (said t "a.pp.ml" = Some [ "Card"; "Fur" ] && said t "b.pp.mli" = Some [] && said t "c.pp.ml" = None && asked () = both);
  let t = start () in
  learn t both;
  Hunt_unit.check "it is remembered" (said t "a.pp.ml" = Some [ "Card"; "Fur" ] && asked () = []);
  Sys.remove (folder / "b.pp.mli");
  Out_channel.with_open_bin (folder / "b.pp.mli") (fun out -> output_string out "Money");
  Unix.utimes (folder / "b.pp.mli") 1. 1.;
  learn t both;
  Hunt_unit.check "another one" (said t "b.pp.mli" = Some [ "Money" ] && asked () = [ "b.pp.mli" ]);
  learn t [ "a.pp.ml" ];
  Hunt_unit.check "one that is gone" (said (start ()) "b.pp.mli" = None);
  Hunt_unit.check "one that it cannot read" (match learn t [ "broken.ml" ] with () -> false | exception Failure why -> Hunt_unit.contains why "unreadable")
