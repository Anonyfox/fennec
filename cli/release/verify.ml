(* See verify.mli. Classify the build's assets.ml as the real embed, the dev stub, or absent.

   We read the text of the generated module (see embed.mli) and do not run it. The file count is read from the assembled web-root dir on
   disk (the source of truth), not parsed out of the module. *)

type assets =
  | Embedded of int
  | Stub
  | No_webroot

let assets (t : Target.t) : assets =
  if not (Sys.file_exists t.Target.assets_ml) then No_webroot
  else
    match Util.read_file t.Target.assets_ml with
    | exception _ -> No_webroot
    | text -> if Embed.is_source text then Embedded (Util.count_files t.Target.webroot) else Stub

(* js_of_ocaml writes the map as the last line, a data: URL. *)
let carries_source_map (bundle : string) : bool = Util.contains bundle "//# sourceMappingURL=data:"

let%test "a bundle with its source map in it is told from one without" =
  carries_source_map "var a=1;\n//# sourceMappingURL=data:application/json;base64,e30=\n" && not (carries_source_map "var a=1;\n")

let source_maps (t : Target.t) : string list =
  let rec bundles dir =
    match Sys.readdir dir with
    | exception Sys_error _ -> []
    | names ->
        Array.sort compare names;
        List.concat_map
          (fun name ->
            let path = Filename.concat dir name in
            if Sys.is_directory path then bundles path else if name = "main.js" then [ path ] else [])
          (Array.to_list names)
  in
  List.filter (fun path -> carries_source_map (Util.read_file path)) (bundles (Filename.concat t.Target.webroot "_apps"))
