type rule = { context : string; targets : string list; folder : string; run : string list; libraries : string list }

type sexp = Atom of string | List of sexp list

(* dune's own way of writing them: an atom with a blank or a bracket in it is in quotes, with \ in front of what would end it *)
let read text =
  let length = String.length text in
  let is_end c = c = '(' || c = ')' || c = '"' || c = ' ' || c = '\n' || c = '\t' || c = '\r' in
  let quoted from =
    let word = Buffer.create 32 in
    let rec go i =
      if i >= length then failwith "a text without its end"
      else
        match text.[i] with
        | '"' -> i + 1
        | '\\' when i + 1 < length ->
          (match text.[i + 1] with
           | 'n' -> Buffer.add_char word '\n'
           | 't' -> Buffer.add_char word '\t'
           | c -> Buffer.add_char word c);
          go (i + 2)
        | c -> Buffer.add_char word c; go (i + 1)
    in
    let next = go from in
    (Atom (Buffer.contents word), next)
  in
  let rec all i found =
    if i >= length then (List.rev found, i)
    else
      match text.[i] with
      | ')' -> (List.rev found, i)
      | '(' ->
        let inner, closed = all (i + 1) [] in
        if closed >= length then failwith "a bracket without its end";
        all (closed + 1) (List inner :: found)
      | '"' -> let atom, next = quoted (i + 1) in all next (atom :: found)
      | c when is_end c -> all (i + 1) found
      | _ ->
        let next = ref i in
        while !next < length && not (is_end text.[!next]) do incr next done;
        all !next (Atom (String.sub text i (!next - i)) :: found)
  in
  let found, stopped = all 0 [] in
  if stopped < length then failwith "a bracket too many";
  found

let field name fields = List.find_map (function List (Atom n :: values) when n = name -> Some values | _ -> None) fields

(* the one program of an action, and the folder that it runs in: what else stands around it says where its output goes *)
let rec program folder = function
  | List (Atom "run" :: words) -> Some (folder, List.filter_map (function Atom word -> Some word | List _ -> None) words)
  | List (Atom "chdir" :: Atom into :: rest) -> List.find_map (program (if into = "." then folder else into)) rest
  | List (_ :: rest) -> List.find_map (program folder) rest
  | List [] | Atom _ -> None

let rec atoms = function List inner -> List.concat_map atoms inner | Atom word -> [ word ]
let is_library_in_c path = let name = Filename.basename path in String.starts_with ~prefix:"dll" name && Filename.extension name = ".so"

let below prefix path = if String.starts_with ~prefix path then Some (String.sub path (String.length prefix) (String.length path - String.length prefix)) else None

let plain path =
  let one place = function ".." -> (match place with _ :: above -> above | [] -> []) | "." | "" -> place | part -> part :: place in
  String.concat "/" (List.rev (List.fold_left one [] (String.split_on_char '/' path)))

let rules ~root text =
  let files context targets =
    let rec all = function List inner -> List.concat_map all inner | Atom path -> Option.to_list (below (Filename.concat root context ^ "/") path) in
    Option.fold ~none:[] ~some:(fun files -> List.concat_map all files) (List.find_map (function List inner -> field "files" inner | Atom _ -> None) targets)
  in
  let rule = function
    | Atom _ -> None
    | List fields -> (
      match (field "context" fields, field "targets" fields, Option.bind (field "action" fields) (List.find_map (program ""))) with
      | Some [ Atom context ], Some targets, Some (folder, run) ->
        let in_context path = Option.value (below (Filename.concat root context ^ "/") path) ~default:path in
        let read = Option.fold ~none:[] ~some:(List.concat_map atoms) (field "deps" fields) in
        let folder = if folder = Filename.concat root context then "" else in_context folder in
        Some { context; targets = files context targets; folder; run; libraries = List.map in_context (List.filter is_library_in_c read) }
      | _ -> None)
  in
  List.filter_map rule (read text)

type word = Word of string | Source of string | Object of string | Folders | Opened
type t = { pre : word list option; ppx : word list option; compile : word list; visible : string list; hidden : string list }

let of_dune source = Filename.extension source = ".ml-gen"

(* web/a.mlx is made into web/a.mlx.ml and that into web/a.mlx.pp.ml, lib/b.ml into lib/b.pp.ml *)
let made source = if List.mem (Filename.extension source) [ ".ml"; ".mli"; ".ml-gen" ] then None else Some (source ^ ".ml")

let prepared source =
  if of_dune source then source else if made source <> None then source ^ ".pp.ml" else Filename.remove_extension source ^ ".pp" ^ Filename.extension source

let compiled source = if Filename.extension source = ".mli" then ".cmi" else ".cmo"

let questions ~source ~objects ~name =
  (Filename.concat objects name ^ compiled source) :: (if of_dune source then [] else prepared source :: Option.to_list (made source))

let derive rules ~context ~source ~objects ~name =
  let command target = List.find_opt (fun rule -> rule.context = context && List.mem target rule.targets) rules |> Option.map (fun rule -> rule.run) in
  let stem = Filename.remove_extension source and made_object = Filename.concat objects name in
  let word text =
    match (below made_object text, below stem text) with
    | Some rest, _ when rest = "" || rest.[0] = '.' -> Object rest
    | _, Some rest when rest = "" || rest.[0] = '.' -> Source rest
    | _ -> Word text
  in
  let words = List.map word in
  let visible = ref [] and hidden = ref [] and seen = ref false in
  (* the folders and what is opened stand in the middle, and belong to the library, not to the file *)
  let rec compile = function
    | (("-I" | "-H") as flag) :: folder :: rest ->
      let folders = if flag = "-I" then visible else hidden in
      folders := folder :: !folders;
      if !seen then compile rest else (seen := true; Folders :: compile rest)
    | "-open" :: _ :: "-open" :: rest -> compile ("-open" :: rest)
    | "-open" :: _ :: rest -> Opened :: compile rest
    (* they are for editors, which read what dune has made *)
    | ("-bin-annot" | "-bin-annot-occurrences") :: rest -> compile rest
    | text :: rest -> word text :: compile rest
    | [] -> []
  in
  Option.map
    (fun run ->
      let compile = compile run in
      { pre = Option.map words (Option.bind (made source) command); ppx = (if of_dune source then None else Option.map words (command (prepared source))); compile; visible = List.rev !visible; hidden = List.rev !hidden })
    (command (made_object ^ compiled source))

let fill command ~source ~objects ~name ~opened ~folders =
  let stem = Filename.remove_extension source in
  List.concat_map
    (function
      | Word text -> [ text ]
      | Source rest -> [ stem ^ rest ]
      | Object rest -> [ Filename.concat objects name ^ rest ]
      | Folders -> folders
      | Opened -> List.concat_map (fun name -> [ "-open"; name ]) opened)
    command

let%fixture said =
  {|((deps ((File (External /opam/bin/ocamlc.opt)))) (targets ((files (/x/_b/default/web/apps/.pages.objs/byte/pages__Shop__Index.cmi /x/_b/default/web/apps/.pages.objs/byte/pages__Shop__Index.cmo)) (directories ())))
 (context default)
 (action (chdir /x/_b/default (run /opam/bin/ocamlc.opt -w -40 -bin-annot -I web/apps/.pages.objs/byte -I /opam/lib/fur -H /opam/lib/eio -no-alias-deps
   -open Pages -open Pages__Shop -o web/apps/.pages.objs/byte/pages__Shop__Index.cmo -c -impl web/apps/shop/index.mlx.pp.ml))))
((deps ()) (targets ((files (/x/_b/default/web/apps/shop/index.mlx.ml)) (directories ()))) (context default)
 (action (chdir /x/_b/default (with-stdout-to web/apps/shop/index.mlx.ml (chdir . (run /opam/bin/fur mlx web/apps/shop/index.mlx))))))
((deps ()) (targets ((files (/x/_b/default/web/apps/shop/index.mlx.pp.ml)) (directories ()))) (context default)
 (action (chdir /x/_b/default (progn (chdir . (run .ppx/1e/ppx.exe --cookie "library-name=\"pages\"" -o web/apps/shop/index.mlx.pp.ml --impl web/apps/shop/index.mlx.ml))
   (diff? web/apps/shop/index.mlx web/apps/shop/index.mlx.ppx-corrected)))))|}

type linked = { program : string; archives : string list; modules : string list; stubs : string list }

(* A native program says .cmxa where one in bytecode has .cma, and the two lie side by side. *)
let linked rules ~context ~target =
  let of_ rule =
    let archive word = match Filename.extension word with ".cma" -> Some word | ".cmxa" -> Some (Filename.remove_extension word ^ ".cma") | _ -> None in
    let is_module word = List.mem (Filename.extension word) [ ".cmo"; ".cmx" ] in
    { program = List.hd rule.run; archives = List.filter_map archive rule.run; modules = List.filter is_module rule.run; stubs = List.sort_uniq compare (List.map Filename.dirname rule.libraries) }
  in
  Option.map of_ (List.find_opt (fun rule -> rule.context = context && List.mem target rule.targets) rules)

let%test "the commands of one page are those of another, in another folder" =
  let objects = "web/apps/.pages.objs/byte" in
  let recipe = derive (rules ~root:"/x/_b" said) ~context:"default" ~source:"web/apps/shop/index.mlx" ~objects ~name:"pages__Shop__Index" in
  let fill words = fill words ~source:"web/apps/shop/products/new.mlx" ~objects ~name:"pages__Shop__Products__New" ~opened:[ "Pages"; "Pages__Shop"; "Pages__Shop__Products" ] ~folders:[ "-I"; "all" ] in
  match recipe with
  | Some { pre = Some pre; ppx = Some ppx; compile; visible; hidden } ->
    fill pre = [ "/opam/bin/fur"; "mlx"; "web/apps/shop/products/new.mlx" ]
    && fill ppx = [ ".ppx/1e/ppx.exe"; "--cookie"; "library-name=\"pages\""; "-o"; "web/apps/shop/products/new.mlx.pp.ml"; "--impl"; "web/apps/shop/products/new.mlx.ml" ]
    && fill compile
       = [ "/opam/bin/ocamlc.opt"; "-w"; "-40"; "-I"; "all"; "-no-alias-deps"; "-open"; "Pages"; "-open"; "Pages__Shop"; "-open"; "Pages__Shop__Products"; "-o"; objects ^ "/pages__Shop__Products__New.cmo";
           "-c"; "-impl"; "web/apps/shop/products/new.mlx.pp.ml" ]
    && visible = [ objects; "/opam/lib/fur" ] && hidden = [ "/opam/lib/eio" ]
  | _ -> false

let%test "a file that dune does not know, and what is no answer" =
  derive (rules ~root:"/x/_b" said) ~context:"browser" ~source:"web/apps/shop/index.mlx" ~objects:"web/apps/.pages.objs/byte" ~name:"pages__Shop__Index" = None
  && List.for_all (fun text -> Hunt_unit.raised (fun () -> rules ~root:"/x" text) <> None) [ "(a"; "a)"; "(\"a)" ] && rules ~root:"/x" "" = []

let%test "where a program runs" =
  let said = {|((targets ((files (/x/_b/browser/web/run/a.js)) (directories ()))) (context browser) (action (chdir /x/_b/browser/web/run (chdir . (run /js link -o a.js)))))
    ((targets ((files (/x/_b/browser/b.js)) (directories ()))) (context browser) (action (chdir /x/_b/browser (run /js b.cma))))|} in
  List.map (fun rule -> rule.folder) (rules ~root:"/x/_b" said) = [ "web/run"; "" ]

let%test "what is asked for: what the compiler makes, and what it makes that of" =
  questions ~source:"web/a.mlx" ~objects:".app.objs/byte" ~name:"a" = [ ".app.objs/byte/a.cmo"; "web/a.mlx.pp.ml"; "web/a.mlx.ml" ]
  && questions ~source:"lib/b.ml" ~objects:"o" ~name:"b" = [ "o/b.cmo"; "lib/b.pp.ml" ] && questions ~source:"lib/b.mli" ~objects:"o" ~name:"b" = [ "o/b.cmi"; "lib/b.pp.mli" ]
  && questions ~source:"web/pages.ml-gen" ~objects:"o" ~name:"pages" = [ "o/pages.cmo" ]

let%test "what a program is linked from" =
  let said =
    {|((deps ((File (External /opam/lib/zlib/../stublibs/dllzlib_stubs.so)) (File (In_build_dir _build/d/default/lib/a/dlla_stubs.so)) (File (In_build_dir _build/d/default/lib/a/a.cma))))
       (targets ((files (_build/d/default/server.bc)) (directories ()))) (context default)
       (action (chdir _build/d/default (run /opam/bin/ocamlc.opt -o server.bc /opam/lib/zlib/zlib.cma -I lib/a lib/a/a.cma app.cmxa .server.eobjs/byte/dune__exe__Server.cmo))))|}
  in
  linked (rules ~root:"_build/d" said) ~context:"default" ~target:"server.bc"
  = Some { program = "/opam/bin/ocamlc.opt"; archives = [ "/opam/lib/zlib/zlib.cma"; "lib/a/a.cma"; "app.cma" ]; modules = [ ".server.eobjs/byte/dune__exe__Server.cmo" ]; stubs = [ "/opam/lib/zlib/../stublibs"; "lib/a" ] }
