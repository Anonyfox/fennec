(* See stale_copies.mli. *)

let read path = try Some (In_channel.with_open_bin path In_channel.input_all) with Sys_error _ -> None
let size path = match Unix.stat path with { Unix.st_kind = S_REG; st_size; _ } -> Some st_size | _ -> None | exception Unix.Unix_error _ -> None

(* only a copy that exists can be wrong; the sizes settle most cases without reading *)
let differs ~root ~context file =
  let source = Filename.concat root file and copy = Filename.concat context file in
  match size copy with
  | None -> false
  | Some copied -> (match size source with Some n -> n <> copied || read source <> read copy | None -> false)

let rec files_under ~root path =
  match Sys.readdir (Filename.concat root path) with
  | exception Sys_error _ -> [ path ]
  | entries ->
    let below name = if path = Filename.current_dir_name then name else Filename.concat path name in
    List.concat_map
      (fun name -> if name.[0] = '.' || name.[0] = '_' || name = "node_modules" then [] else files_under ~root (below name))
      (Array.to_list entries)

(* A digest covers the owner's right to execute, the one thing about a source that can be changed for a
   moment without changing what it says: with it flipped dune copies the file, and again once it is back. *)
let recopy ~root ~build files =
  let mode file = (Unix.stat (Filename.concat root file)).Unix.st_perm in
  let was = List.map (fun file -> (file, mode file)) files in
  let set f = List.iter (fun (file, perm) -> Unix.chmod (Filename.concat root file) (f perm)) was in
  Fun.protect ~finally:(fun () -> set Fun.id) (fun () -> set (fun perm -> perm lxor 0o100); ignore (build files));
  ignore (build files)

let heal_with ~root ~context ~build dirs =
  match List.filter (differs ~root ~context) (List.concat_map (files_under ~root) dirs) with
  | [] -> []
  | edited when not (build edited) -> []
  | edited ->
    let wrong = List.filter (differs ~root ~context) edited in
    if wrong <> [] then recopy ~root ~build wrong;
    wrong

let heal ~root ~context ~dune dirs =
  let build files =
    let targets = String.concat " " (List.map Filename.quote files) in
    Sys.command (Printf.sprintf "cd %s && %s %s >/dev/null 2>&1" (Filename.quote root) dune targets) = 0
  in
  heal_with ~root ~context ~build dirs

let notice files = Printf.sprintf "dune had kept an old copy of %s — replaced" (String.concat ", " files)

let%test "an edit is built; a copy recorded wrongly is made again, the source left as it was" =
  let root = Filename.temp_dir "fennec-stale" "" in
  let path = List.fold_left Filename.concat root in
  let write p s = Out_channel.with_open_bin p (fun oc -> output_string oc s) in
  let source = path [ "src"; "a" ] and copy = path [ "_ctx"; "src"; "a" ] in
  let mode () = (Unix.stat source).Unix.st_perm in
  List.iter (fun d -> Unix.mkdir d 0o755) [ path [ "src" ]; path [ "_ctx" ]; path [ "_ctx"; "src" ] ];
  Fun.protect ~finally:(fun () -> List.iter Sys.remove [ source; copy ]; List.iter Unix.rmdir [ path [ "_ctx"; "src" ]; path [ "_ctx" ]; path [ "src" ]; root ])
    (fun () ->
      write source "new"; write copy "old"; Unix.chmod source 0o644;
      (* dune: copies what is not as it recorded it *)
      let builds = ref 0 and recorded = ref ("before", 0o644) in
      let build _ =
        incr builds;
        let now = (Option.get (read source), mode ()) in
        if now <> !recorded then (recorded := now; write copy (fst now));
        true
      in
      let heal () = builds := 0; let healed = heal_with ~root ~context:(path [ "_ctx" ]) ~build [ "src" ] in (healed, !builds) in
      let edited = heal () in
      let still = heal () in
      write copy "old" (* recorded as current all the same *);
      let wrong = heal () in
      edited = ([], 1) && still = ([], 0) && wrong = ([ "src/a" ], 3) && read copy = Some "new" && mode () = 0o644)
