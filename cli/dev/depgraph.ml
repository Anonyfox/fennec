(* See depgraph.mli. One node per module of a scanned library/executable; its files are the sources
   its [.impl.d]/[.intf.d] name, its edges the module names those list, resolved once at load. *)

type node = {
  files : string list;      (* workspace-relative sources: the .ml/.mlx and/or .mli *)
  mutable reads : int list; (* resolved edges *)
}

type t = {
  nodes : node array;
  by_file : (string, int) Hashtbl.t;
  readers : int list array; (* reverse edges *)
}

(* "x.mlx.pp.ml" → "x.mlx", "x.pp.ml" → "x.ml", "x.pp.mli" → "x.mli", "x.mlx.ml" → "x.mlx" *)
let source_of path =
  let strip s suf = String.sub s 0 (String.length s - String.length suf) in
  if String.ends_with ~suffix:".pp.ml" path then
    let base = strip path ".pp.ml" in
    if String.ends_with ~suffix:".mlx" base then base else base ^ ".ml"
  else if String.ends_with ~suffix:".pp.mli" path then strip path ".pp.mli" ^ ".mli"
  else if String.ends_with ~suffix:".mlx.ml" path then strip path ".ml"
  else path

(* ".sandpaw_app.objs" → Some (`Lib "sandpaw_app"); ".server.eobjs" → Some `Exe *)
let objs_kind dir =
  let b = Filename.basename dir in
  if String.length b > 1 && b.[0] = '.' && String.ends_with ~suffix:".eobjs" b then Some `Exe
  else if String.length b > 1 && b.[0] = '.' && String.ends_with ~suffix:".objs" b then
    Some (`Lib (String.sub b 1 (String.length b - 6)))
  else None

let of_d_files entries =
  (* group by (objs dir, module) *)
  let modules : (string * string, string list * string list) Hashtbl.t = Hashtbl.create 64 in
  let order = ref [] in
  let wrapped : (string, unit) Hashtbl.t = Hashtbl.create 8 in
  List.iter
    (fun (dir, base, contents) ->
      match objs_kind dir with
      | None -> ()
      | Some kind ->
        let stem =
          if String.ends_with ~suffix:".impl.d" base then Some (String.sub base 0 (String.length base - 7))
          else if String.ends_with ~suffix:".intf.d" base then Some (String.sub base 0 (String.length base - 7))
          else None
        in
        Option.iter
          (fun stem ->
            let prefix = match kind with `Exe -> "dune__exe__" | `Lib l -> l ^ "__" in
            let name =
              if String.starts_with ~prefix stem then (
                Hashtbl.replace wrapped dir ();
                String.sub stem (String.length prefix) (String.length stem - String.length prefix))
              else stem
            in
            let name = String.capitalize_ascii name in
            let line = match String.index_opt contents '\n' with Some i -> String.sub contents 0 i | None -> contents in
            match String.index_opt line ':' with
            | None -> ()
            | Some colon ->
              let file = source_of (String.trim (String.sub line 0 colon)) in
              let names =
                String.sub line (colon + 1) (String.length line - colon - 1)
                |> String.split_on_char ' ' |> List.filter (fun s -> s <> "")
              in
              let key = (dir, name) in
              let files, deps = Option.value (Hashtbl.find_opt modules key) ~default:([], []) in
              if not (Hashtbl.mem modules key) then order := key :: !order;
              Hashtbl.replace modules key ((if List.mem file files then files else file :: files), names @ deps))
          stem)
    entries;
  let keys = Array.of_list (List.rev !order) in
  let index = Hashtbl.create (Array.length keys) in
  Array.iteri (fun i k -> Hashtbl.replace index k i) keys;
  (* top-level names: an unwrapped library's modules, a wrapped library's own name (all its modules) *)
  let global : (string, int) Hashtbl.t = Hashtbl.create 64 in
  Array.iteri
    (fun i (dir, name) ->
      match objs_kind dir with
      | Some (`Lib lib) ->
        if Hashtbl.mem wrapped dir then Hashtbl.add global (String.capitalize_ascii lib) i
        else Hashtbl.add global name i
      | _ -> ())
    keys;
  let nodes = Array.map (fun k -> { files = fst (Hashtbl.find modules k); reads = [] }) keys in
  Array.iteri
    (fun i (dir, _) ->
      let _, names = Hashtbl.find modules keys.(i) in
      let resolve n =
        match Hashtbl.find_opt index (dir, n) with
        | Some j -> [ j ]
        | None -> Hashtbl.find_all global n
      in
      nodes.(i).reads <- List.concat_map resolve names |> List.filter (( <> ) i) |> List.sort_uniq compare)
    keys;
  let by_file = Hashtbl.create 64 in
  Array.iteri (fun i n -> List.iter (fun f -> Hashtbl.replace by_file f i) n.files) nodes;
  let readers = Array.make (Array.length nodes) [] in
  Array.iteri (fun i n -> List.iter (fun j -> readers.(j) <- i :: readers.(j)) n.reads) nodes;
  { nodes; by_file; readers }

(* the [.d] files under [dir]: descend plain dirs, read [.objs]/[.eobjs] dirs *)
let rec scan ~context rel acc =
  let abs = if rel = "" then context else Filename.concat context rel in
  match Sys.readdir abs with
  | exception Sys_error _ -> acc
  | names ->
    Array.fold_left
      (fun acc n ->
        let rel' = if rel = "" then n else Filename.concat rel n in
        let abs' = Filename.concat abs n in
        if not (try Sys.is_directory abs' with Sys_error _ -> false) then acc
        else if objs_kind rel' <> None then
          (try Sys.readdir abs' with Sys_error _ -> [||])
          |> Array.fold_left
               (fun acc f ->
                 if String.ends_with ~suffix:".impl.d" f || String.ends_with ~suffix:".intf.d" f then
                   match In_channel.with_open_bin (Filename.concat abs' f) In_channel.input_all with
                   | contents -> (rel', f, contents) :: acc
                   | exception Sys_error _ -> acc
                 else acc)
               acc
        (* other dot-dirs hold no modules; [_client] is the generated browser mirror of web/ (same
           unwrapped names, files nobody edits) *)
        else if (n <> "" && n.[0] = '.') || n = "_client" then acc
        else scan ~context rel' acc)
      acc names

let load ~context ~roots =
  let roots = match roots with [] -> [ "" ] | rs -> rs in
  of_d_files (List.fold_left (fun acc r -> scan ~context r acc) [] roots)

let closure next start =
  let seen = Hashtbl.create 16 in
  let rec go = function
    | [] -> ()
    | i :: rest ->
      if Hashtbl.mem seen i then go rest
      else (
        Hashtbl.replace seen i ();
        go (next i @ rest))
  in
  go [ start ];
  seen

let reads t file =
  match Hashtbl.find_opt t.by_file file with
  | None -> []
  | Some i -> Hashtbl.fold (fun j () acc -> t.nodes.(j).files @ acc) (closure (fun j -> t.nodes.(j).reads) i) [] |> List.sort_uniq compare

let dependents t file =
  match Hashtbl.find_opt t.by_file file with
  | None -> []
  | Some i ->
    Hashtbl.fold (fun j () acc -> if j = i then acc else t.nodes.(j).files @ acc) (closure (fun j -> t.readers.(j)) i) []
    |> List.sort_uniq compare

(* ──── tests: the brochure's shape — a wrapped app lib, an unwrapped components lib, an exe ──── *)

let%fixture app = "w/web/apps/shop/.shop_app.objs"
let%fixture comps = "w/web/components/.shop_components.objs"
let%fixture g () =
  of_d_files
    [ (app, "shop_app__Layout.impl.d", "w/web/apps/shop/layout.mlx.pp.ml: Fur Nav Footer\n");
      (app, "shop_app__Index.impl.d", "w/web/apps/shop/index.mlx.pp.ml: Fur Hero\n");
      (app, "shop_app__Cart.impl.d", "w/web/apps/shop/cart.mlx.pp.ml: Fur Price\n");
      (app, "shop_app__Routes.impl.d", "w/web/apps/shop/routes.ml: Fur Index Layout Cart Router\n");
      (comps, "nav.impl.d", "w/web/components/nav.mlx.pp.ml: Fur Link\n");
      (comps, "link.impl.d", "w/web/components/link.mlx.pp.ml: Fur\n");
      (comps, "link.intf.d", "w/web/components/link.pp.mli: Fur\n");
      (comps, "footer.impl.d", "w/web/components/footer.mlx.pp.ml: Fur\n");
      (comps, "hero.impl.d", "w/web/components/hero.mlx.pp.ml: Fur Link\n");
      (comps, "price.impl.d", "w/web/components/price.mlx.pp.ml: Fur\n");
      ("w/.server.eobjs", "dune__exe__Server.impl.d", "w/server.ml: Fennec Shop_app\n") ]

let%test "reads: a page reads its components transitively, interface files included; the framework is dropped" =
  reads (g ()) "w/web/apps/shop/index.mlx"
  = [ "w/web/apps/shop/index.mlx"; "w/web/components/hero.mlx"; "w/web/components/link.mli"; "w/web/components/link.mlx" ]

let%test "dependents: a leaf component reaches the pages that use it — and, through the wrapped lib name, the server" =
  dependents (g ()) "w/web/components/link.mli"
  = [ "w/server.ml"; "w/web/apps/shop/index.mlx"; "w/web/apps/shop/layout.mlx"; "w/web/apps/shop/routes.ml";
      "w/web/components/hero.mlx"; "w/web/components/nav.mlx" ]

let%test "dependents: an unused component reaches only what really reads it" =
  dependents (g ()) "w/web/components/price.mlx" |> List.mem "w/web/apps/shop/index.mlx" |> not
  && List.mem "w/web/apps/shop/cart.mlx" (dependents (g ()) "w/web/components/price.mlx")

let%test "an unknown file answers nothing" = reads (g ()) "w/elsewhere.ml" = [] && dependents (g ()) "w/elsewhere.ml" = []

let%test "source names: preprocessed paths map back to what the user edits" =
  source_of "a/x.mlx.pp.ml" = "a/x.mlx" && source_of "a/x.pp.ml" = "a/x.ml" && source_of "a/x.pp.mli" = "a/x.mli"
  && source_of "a/x.ml" = "a/x.ml" && source_of "a/x.mlx.ml" = "a/x.mlx"
