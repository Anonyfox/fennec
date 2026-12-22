(* See stale_copies.mli. *)

let read path = try Some (In_channel.with_open_bin path In_channel.input_all) with Sys_error _ -> None
let size path = match Unix.stat path with { Unix.st_kind = S_REG; st_size; _ } -> Some st_size | _ -> None | exception Unix.Unix_error _ -> None

(* only a copy that exists can be wrong; the sizes settle most cases without reading *)
let differs ~context file =
  let copy = Filename.concat context file in
  match size file, size copy with
  | Some a, Some b -> a <> b || read file <> read copy
  | _ -> false

let rec files_under path =
  match Sys.is_directory path with
  | exception Sys_error _ -> []
  | false -> [ path ]
  | true ->
    let entries = try Array.to_list (Sys.readdir path) with Sys_error _ -> [] in
    let below name = if path = Filename.current_dir_name then name else Filename.concat path name in
    List.concat_map (fun name -> if name.[0] = '.' || name.[0] = '_' || name = "node_modules" then [] else files_under (below name)) entries

let heal ~build_dir ~context ~build roots =
  match List.filter (differs ~context) (List.concat_map files_under roots) with
  | [] -> []
  | edited when not (build edited) -> []
  | edited ->
    let wrong = List.filter (differs ~context) edited in
    if wrong <> [] then (try Sys.remove (Filename.concat build_dir ".db") with Sys_error _ -> ());
    wrong

let%test "an edit is built; a copy that stays wrong costs dune its record" =
  let dir = Filename.temp_dir "fennec-stale" "" in
  let path = List.fold_left Filename.concat dir in
  let write p s = Out_channel.with_open_bin p (fun oc -> output_string oc s) in
  List.iter (fun d -> Unix.mkdir d 0o755) [ path [ "src" ]; path [ "build" ]; path [ "build"; "src" ] ];
  let source = path [ "src"; "a" ] and copy = path [ "build"; "src"; "a" ] and record = path [ "build"; ".db" ] in
  (* the context holds copies under the same relative names, as dune's does *)
  let cwd = Sys.getcwd () in
  Fun.protect ~finally:(fun () -> Sys.chdir cwd; List.iter Sys.remove (List.filter Sys.file_exists [ source; copy; record ]);
                         List.iter Unix.rmdir [ path [ "build"; "src" ]; path [ "build" ]; path [ "src" ]; dir ])
    (fun () ->
      Sys.chdir dir;
      write source "new"; write copy "old"; write record "";
      let heal build = heal ~build_dir:"build" ~context:"build" ~build [ "src" ] in
      let copies _ = write copy "new"; true in
      let failed = heal (fun _ -> false) and kept = Sys.file_exists record in
      let wrong = heal (fun _ -> true) and dropped = not (Sys.file_exists record) in
      let edited = heal copies in
      failed = [] && kept && wrong = [ "src/a" ] && dropped && edited = [] && heal (fun _ -> failwith "nothing to build") = [])
