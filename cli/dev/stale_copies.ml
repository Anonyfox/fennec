(* See stale_copies.mli. *)

let read path = try Some (In_channel.with_open_bin path In_channel.input_all) with Sys_error _ -> None
let size path = match Unix.stat path with { Unix.st_kind = S_REG; st_size; _ } -> Some st_size | _ -> None | exception Unix.Unix_error _ -> None

(* only a copy that exists can be wrong; the sizes settle most cases without reading *)
let is_other ~root ~context file =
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
  Fun.protect ~finally:(fun () -> set Fun.id) (fun () -> set (fun perm -> perm lxor 0o100); build files);
  build files

let heal_with ~root ~context ~build dirs =
  match List.filter (is_other ~root ~context) (List.concat_map (files_under ~root) dirs) with
  | [] -> []
  | edited -> (
    build edited;
    match List.filter (is_other ~root ~context) edited with
    | [] -> []
    | wrong ->
      recopy ~root ~build wrong;
      (* one that differs even now is not dune's to copy: a leftover, or a rule's own output *)
      List.filter (fun file -> not (is_other ~root ~context file)) wrong)

let%test "an edit is built; a copy recorded wrongly is made again, the source left as it was [budget 2000ms: a tree of files on disk]" =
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
        if now <> !recorded then (recorded := now; write copy (fst now))
      in
      let heal () = builds := 0; let healed = heal_with ~root ~context:(path [ "_ctx" ]) ~build [ "src" ] in (healed, !builds) in
      let edited = heal () in
      let still = heal () in
      write copy "old" (* recorded as current all the same *);
      let wrong = heal () in
      let mended = read copy = Some "new" && mode () = 0o644 in
      write copy "a rule's";
      let not_dunes = heal_with ~root ~context:(path [ "_ctx" ]) ~build:ignore [ "src" ] in
      edited = ([], 1) && still = ([], 0) && wrong = ([ "src/a" ], 3) && mended && not_dunes = [])

(* a command line has a limit (128 kB on Linux), which the files of a switched branch can pass *)
let rec in_batches f = function
  | [] -> ()
  | files -> f (List.filteri (fun k _ -> k < 500) files); in_batches f (List.filteri (fun k _ -> k >= 500) files)

let%test "in batches: each file once, in order" =
  let seen = ref [] in
  let files = List.init 1201 string_of_int in
  in_batches (fun batch -> seen := batch :: !seen) files;
  List.map List.length !seen = [ 201; 500; 500 ] && List.concat (List.rev !seen) = files

let heal ?env ?(flags = []) ~root ~context dirs =
  let build =
    in_batches (fun files ->
        ignore (Build_dir.in_turn ~context ~worked:Command.succeeded (fun () -> Command.run ?env ([ "dune"; "build"; "--root"; root ] @ flags @ files))))
  in
  heal_with ~root ~context ~build dirs

let notice files = Printf.sprintf "dune had kept an old copy of %s — replaced" (String.concat ", " files)
