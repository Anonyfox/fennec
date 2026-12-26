open Discover_model

type interface_input = {
  package : string;
  library : string;
  root : string;
  file : string;
}

let read_file path =
  try Some (In_channel.with_open_bin path In_channel.input_all) with _ -> None

(* in the same order everywhere: it decides between two that are as good *)
let entries_of dir =
  let entries = Sys.readdir dir in
  Array.sort String.compare entries;
  entries

let rec collect acc dir suffix =
  match entries_of dir with
  | exception _ -> acc
  | entries ->
    Array.fold_left
      (fun acc name ->
        let path = Filename.concat dir name in
        if name = "_build" || name = "node_modules" || (String.length name > 0 && name.[0] = '.') then acc
        else if (try Sys.is_directory path with _ -> false) then collect acc path suffix
        else if Filename.check_suffix path suffix then path :: acc
        else acc)
      acc entries

let collect_direct dir suffix =
  match entries_of dir with
  | exception _ -> []
  | entries ->
    Array.fold_left
      (fun acc name ->
        let path = Filename.concat dir name in
        if (try Sys.is_directory path with _ -> false) then acc
        else if Filename.check_suffix path suffix then path :: acc
        else acc)
      [] entries

let rel ~root path =
  let prefix = if Filename.is_relative root then root else root in
  let n = String.length prefix in
  if String.length path > n && String.sub path 0 n = prefix then
    let start = if path.[n] = '/' then n + 1 else n in
    String.sub path start (String.length path - start)
  else path

let digest_string s = Digestif.SHA1.(to_hex (digest_string s))

let digest_file path = match read_file path with Some s -> digest_string s | None -> ""

let str_contains hay needle = Normalize.contains ~needle hay

let package_of_path path =
  match String.split_on_char '/' path with ("hunt" | "paw" | "fur") as package :: _ -> package | "cli" :: _ -> "fennec-cli" | _ -> "fennec"

let library_of_public_name = function
  | "fennec" -> "fennec"
  | p -> p

let module_name s = String.capitalize_ascii (String.map (function '-' | '.' -> '_' | c -> c) s)

let wrapped_false text = str_contains text "(wrapped false)"

let stanza_atom name text =
  let marker = "(" ^ name in
  let len = String.length text and m = String.length marker in
  let rec find i =
    if i + m >= len then None
    else if String.sub text i m = marker then
      let j = ref (i + m) in
      while !j < len && (text.[!j] = ' ' || text.[!j] = '\n' || text.[!j] = '\t') do
        incr j
      done;
      let k = ref !j in
      while !k < len && text.[!k] <> ')' && text.[!k] <> ' ' && text.[!k] <> '\n' && text.[!k] <> '\t' do
        incr k
      done;
      Some (String.sub text !j (!k - !j))
    else find (i + 1)
  in
  find 0

let public_name_of_dune text =
  stanza_atom "public_name" text

let library_name_of_dune text = stanza_atom "name" text

let root_for_interface ~dune_text ~public_name ~file =
  let file_root = Doc_extract.root_module_of_file file in
  if public_name = "fennec" then "Fennec"
  (* index the names userland can actually WRITE. [Pulse] is the conventional alias on both sides: on
     the server [module Pulse = Fennec_pulse_app] (publish / collection / Schedule …), in a component
     the live client's top-level [Pulse] (connect / subscribe / call …) — both index as [Pulse]. The
     layers beneath keep their real names ([Fennec_pulse.*], [Fennec_pulse_live.*], [Ddp_client.*]):
     an invented [Pulse.Live.Client.x] path would be a name no user code can compile. *)
  else if public_name = "fennec.pulse.app" then "Pulse"
  else if wrapped_false dune_text then file_root
  else
    let wrapper =
      match library_name_of_dune dune_text with
      | Some name -> module_name name
      | None -> module_name public_name
    in
    if file_root = wrapper then wrapper else wrapper ^ "." ^ file_root

(* The module names a wrapper [.mli] re-exports as public submodules — every [module Foo = …] or
   [module Foo : …] declaration. Used to index a wrapped lib's subfolder [.mli]'s (the paw shape) under
   the public name WITHOUT pulling internal-only modules the wrapper deliberately doesn't expose. *)
let reexported_modules text =
  let len = String.length text in
  let is_id c = (c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') || c = '_' || c = '\'' in
  let kw = "module " in
  let m = String.length kw in
  let acc = ref [] in
  let i = ref 0 in
  while !i + m <= len do
    if String.sub text !i m = kw && (!i = 0 || (match text.[!i - 1] with ' ' | '\t' | '\n' -> true | _ -> false)) then begin
      let j = ref (!i + m) in
      while !j < len && (text.[!j] = ' ' || text.[!j] = '\t') do incr j done;
      let s = !j in
      while !j < len && is_id text.[!j] do incr j done;
      let name = String.sub text s (!j - s) in
      let k = ref !j in
      while !k < len && (text.[!k] = ' ' || text.[!k] = '\t') do incr k done;
      (if String.length name > 0 && name.[0] >= 'A' && name.[0] <= 'Z'
          && !k < len && (text.[!k] = '=' || text.[!k] = ':')
       then acc := name :: !acc);
      i := !j
    end
    else incr i
  done;
  List.sort_uniq compare !acc

let module_of_file file = String.capitalize_ascii (Filename.remove_extension (Filename.basename file))

(* hunt is a package of its own, read where it is installed ([dir]): the modules its facade shows, each at the
   name a test writes. [Driver] is no name of its own but declares what [Browser] includes. *)
let hunt_inputs ~dir =
  let input root file = { package = "hunt"; library = "hunt"; root; file = Filename.concat dir file } in
  let facade = Option.value (read_file (Filename.concat dir "hunt.mli")) ~default:"" in
  input "Hunt" "hunt.mli" :: input "Hunt_unit" "unit/hunt_unit.mli" :: input "Hunt_prop" "prop/hunt_prop.mli"
  :: List.filter_map
       (fun (alias, target) ->
         let file = String.uncapitalize_ascii target ^ ".mli" in
         if alias = target && Sys.file_exists (Filename.concat dir file) then Some (input ("Hunt." ^ alias) file) else None)
       (Doc_extract.module_aliases facade)

(* Paw is one as well: its facade, and in the folders beside it the modules that this shows. Those in [Paw.Parts] are for who builds a
   server of their own, and no answer to an app. *)
let paw_inputs ~dir =
  let facade = Filename.concat dir "paw.mli" in
  let input root file = { package = "paw"; library = "paw"; root; file } in
  let shown = Doc_extract.module_aliases (Option.value (read_file facade) ~default:"") in
  input "Paw" facade
  :: List.filter_map
       (fun file -> let name = module_of_file file in if List.mem (name, name) shown then Some (input ("Paw." ^ name) file) else None)
       (collect [] dir ".mli")

(* Fur: its facade, the files beside it that this shows as they are, and what serves the pages. *)
let fur_inputs ~dir =
  let input library root file = { package = "fur"; library; root; file = Filename.concat dir file } in
  let shown = Doc_extract.module_aliases (Option.value (read_file (Filename.concat dir "fur.mli")) ~default:"") in
  input "fur" "Fur" "fur.mli" :: input "fur.server" "Fur_ssr" "server/fur_ssr.mli" :: input "fur.server" "Fur_email" "server/fur_email.mli"
  :: List.map (fun (name, _) -> input "fur" ("Fur." ^ name) (String.uncapitalize_ascii name ^ ".mli")) shown

(* What Fennec says about a part of Fur, for its models, is what an app finds there. *)
let with_models items =
  let own = "Fennec_fur." and all = "Fennec_fur.All." in
  let of_app (i : public_item) =
    if not (String.starts_with ~prefix:own (i.path ^ ".")) then Some i
    else if not (String.starts_with ~prefix:all i.path) then None
    else
      let path = "Fur." ^ String.sub i.path (String.length all) (String.length i.path - String.length all) in
      Some { i with path; id = "api:" ^ path }
  in
  let items = List.filter_map of_app items in
  let said = List.filter_map (fun (i : public_item) -> if i.library = "fennec.fur" then Some i.id else None) items in
  List.filter (fun (i : public_item) -> i.package <> "fur" || not (List.mem i.id said)) items

(* The typed documents are burrow's, under the names that an app writes: fennec/pulse/sift has them as [include Burrow_sift.Filter]. *)
let sift_inputs ~root ~dir =
  collect_direct (Filename.concat root "fennec/pulse/sift") ".ml"
  |> List.filter_map (fun file ->
         let includes line = if String.starts_with ~prefix:"include Burrow_sift." line then Some (Filename.extension line) else None in
         let shown = Option.bind (read_file file) (fun text -> List.find_map includes (String.split_on_char '\n' text)) in
         Option.map
           (fun name ->
             let of_ = String.uncapitalize_ascii (String.sub name 1 (String.length name - 1)) ^ ".mli" in
             { package = "fennec"; library = "fennec.pulse.sift"; root = module_of_file file; file = Filename.concat dir ("sift/" ^ of_) })
           shown)

let interface_inputs ~root =
  let dunes = collect [] root "dune" in
  List.concat_map
    (fun dune ->
      match read_file dune with
      | None -> []
      | Some dune_text -> (
        match public_name_of_dune dune_text with
        (* what Fennec says to its own command *)
        | None | Some "fennec.host" -> []
        (* a package of its own, though it is still built here *)
        | Some name when name = "fur" || String.starts_with ~prefix:"fur." name -> []
        | Some public_name ->
        let dir = Filename.dirname dune in
        let package = package_of_path (rel ~root dir) in
        let library = library_of_public_name public_name in
        let direct = collect_direct dir ".mli" in
        let direct_inputs =
          List.map
            (fun file ->
              { package; library; root = root_for_interface ~dune_text ~public_name ~file; file })
            direct
        in
        (* A wrapped lib with [(include_subdirs …)] keeps its submodule [.mli]'s in subfolders under ONE
           dune; [collect_direct] only sees the top-level wrapper. So
           also index the subfolder modules the wrapper actually re-exports, at the names that an app writes; the others stay
           unindexed. *)
        let subdir_inputs =
          if not (str_contains dune_text "(include_subdirs") then []
          else
            let wrapper = module_name (match library_name_of_dune dune_text with Some n -> n | None -> public_name) in
            match List.find_opt (fun f -> module_of_file f = wrapper) direct with
            | None -> []
            | Some wf -> (
              match read_file wf with
              | None -> []
              | Some wtext -> (
                match reexported_modules wtext with
                | [] -> []
                | reexports ->
                  collect [] dir ".mli"
                  |> List.filter (fun f -> f <> wf && not (str_contains f "/test/"))
                  |> List.filter_map (fun file ->
                         let mod_name = module_of_file file in
                         if List.mem mod_name reexports then
                           Some { package; library; root = wrapper ^ "." ^ mod_name; file }
                         else None)))
        in
        direct_inputs @ subdir_inputs))
    dunes

let line_of_offset s off =
  let line = ref 1 in
  for i = 0 to min off (String.length s) - 1 do
    if s.[i] = '\n' then incr line
  done;
  !line

type mention_candidate = {
  api : public_item;
  short : string;
  suffix : string;
  short_ok : bool;
  facade : int;
  short_words : string list;
}

(* the names to look for, word by word: a node is reached by the words of a name, and [here] are the
   names that end there. A text is matched by walking on from each of its words. *)
type mention_index = { mutable here : (mention_candidate * int) list; next : mention_index Normalize.Table.t }

let api_candidate (api : public_item) =
  let path = api.path in
  let short =
    match List.rev (String.split_on_char '.' path) with x :: _ -> x | [] -> path
  in
  let suffix =
    match List.rev (String.split_on_char '.' path) with
    | a :: b :: _ -> b ^ "." ^ a
    | _ -> short
  in
  let generic = [ "run"; "get"; "set"; "str"; "bin"; "link"; "string"; "make"; "create"; "style"; "check"; "header"; "status"; "request"; "response" ] in
  let short_ok = String.length short >= 6 && not (List.mem (String.lowercase_ascii short) generic) in
  let facade =
    if str_contains path "Fennec." || str_contains path "Fur." || str_contains path "Pulse." || str_contains path "Hunt." then 4 else 0
  in
  (* code words: an API whose name is a prose stop word ([Paw.use], [Fur.Router.make]) keeps it *)
  { api; short; suffix; short_ok; facade; short_words = Normalize.code_words short }

(* the longest name looked for, in words *)
let longest_mention = 5

let build_mention_index apis : mention_index =
  let node size = { here = []; next = Normalize.Table.create size } in
  let index = node 2048 in
  let add words score candidate =
    let step at w = match Normalize.Table.find_opt at.next w with Some n -> n | None -> let n = node 1 in Normalize.Table.replace at.next w n; n in
    if words <> [] then (let n = List.fold_left step index words in n.here <- (candidate, score) :: n.here)
  in
  List.iter
    (fun (api : public_item) ->
      let candidate = api_candidate api in
      let depth = List.length (String.split_on_char '.' api.path) in
      let suffix_words = Normalize.code_words candidate.suffix in
      if candidate.short_ok || (api.kind = Module && String.length candidate.short >= 3) then
        add candidate.short_words (30 + candidate.facade - (depth * 2)) candidate;
      if suffix_words <> [] then
        add suffix_words (80 + String.length candidate.suffix + candidate.facade) candidate;
      let path_words = Normalize.code_words api.path in
      let path_len = List.length path_words in
      if path_len > 1 && path_len <= longest_mention then
        add path_words (120 + String.length api.path + candidate.facade) candidate)
    apis;
  index

(* [?scope]: the package whose own source this is. There a BARE name ([cookie], unqualified) is that
   package's own — a use of another package's [cookie] would be qualified — so a bare-name hit resolves
   only within it. App code opens modules ([signal] is [Fur.signal]): it passes no scope. *)
let first_api_mentions ?scope (index : mention_index) words =
  let best = Normalize.Table.create 16 in
  (* a candidate found by the last [n] words read, newest first *)
  let foreign_bare c read = match scope with
    | Some package when c.api.package <> package -> List.equal String.equal (List.rev read) c.short_words
    | _ -> false
  in
  let found = ref [] in
  let rec walk at read n = function
    | w :: rest when n < longest_mention -> (
      match Normalize.Table.find_opt at.next w with
      | None -> ()
      | Some at ->
        let read = w :: read in
        if at.here <> [] then found := (read, at.here) :: !found;
        walk at read (n + 1) rest)
    | _ -> ()
  in
  let rec from = function [] -> () | _ :: rest as words -> walk index [] 0 words; from rest in
  from words;
  List.iter
    (fun (read, here) ->
      List.iter
        (fun (candidate, score) ->
          if not (foreign_bare candidate read) then
            match Normalize.Table.find_opt best candidate.api.id with
            | Some old when old >= score -> ()
            | _ -> Normalize.Table.replace best candidate.api.id score)
        here)
    !found;
  Normalize.Table.fold (fun id score acc -> (id, score) :: acc) best []
  |> List.sort (fun (_, a) (_, b) -> Int.compare b a)
  |> List.map fst
  |> List.filteri (fun i _ -> i < 12)

let evidence_id kind rel label text =
  let safe =
    label |> Normalize.words |> (function [] -> [ Filename.basename rel ] | xs -> xs)
    |> String.concat "_"
  in
  Printf.sprintf "%s:%s:%s#%s" kind (String.map (function '/' | '.' -> ':' | c -> c) rel) safe
    (String.sub (digest_string text) 0 6)

let label_near line_text =
  let s = String.trim line_text in
  if s = "" then Filename.basename s else if String.length s > 80 then String.sub s 0 80 else s

(* how well a line says what its window is about *)
let label_score mention_index line words =
  let mentions = List.length (first_api_mentions mention_index words) in
  let marker =
    if str_contains line "let%http" then 5000
    else if str_contains line "send_chunked" then 5000
    else if str_contains line "~multipart" || str_contains line "multipart upload" then 5000
    else if str_contains line "pipe_matched" || str_contains line "Basic_auth" || str_contains line "basic_auth" then 5000
    else if str_contains line "LOCAL state" || str_contains line "Fur.signal" || str_contains line "signal" then 4500
    else if str_contains line "mutable files" || str_contains line "Multipart.part" || str_contains line "multipart uploads" then 4500
    else
    if
      str_contains line "let%test"
      || str_contains line "let%http"
      || str_contains line "let%browser"
      || str_contains line "let%system"
      || str_contains line "check "
      || str_contains line "S.check"
      || str_contains line "Router.page"
      || str_contains line "pipe_matched"
      || str_contains line "~multipart"
    then 8
    else 0
  in
  (mentions * 10) + marker

(* the best of the window's lines, the first among equals *)
let label_from_window fallback window =
  match List.filter (fun (line, score) -> score > 0 && String.trim line <> "") window with
  | [] -> label_near fallback
  | first :: rest -> label_near (fst (List.fold_left (fun (l, top) (line, score) -> if score > top then (line, score) else (l, top)) first rest))

(* the lines around line [idx]: the one above and the four below *)
let window lines idx =
  let lo = max 0 (idx - 1) in
  Array.to_list (Array.sub lines lo (min (Array.length lines - 1) (idx + 4) - lo + 1))

(* the syntax items' usage tokens ("[@cron", "[%q", "let%test"): a line using one is evidence for it.
   A token counts only when the name ends there — "[%q" is not "[%query". *)
let syntax_mentions tokens line =
  List.filter_map
    (fun (token, id) ->
      let n = String.length token and m = String.length line in
      let rec find i =
        if i + n > m then false
        else if Normalize.sub_at line i token && (i + n = m || not (match line.[i + n] with 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' -> true | _ -> false)) then true
        else find (i + 1)
      in
      if find 0 then Some id else None)
    tokens

(* each line's CODE — OCaml comments blanked, their nesting tracked across lines — so a syntax token
   that a comment only talks about ("the shape is forced by [@cron]") is not taken for a use *)
let code_lines lines =
  let depth = ref 0 in
  Array.map
    (fun line ->
      let n = String.length line and b = Buffer.create (String.length line) in
      let i = ref 0 in
      while !i < n do
        if !i + 1 < n && line.[!i] = '(' && line.[!i + 1] = '*' then (incr depth; i := !i + 2)
        else if !depth > 0 && !i + 1 < n && line.[!i] = '*' && line.[!i + 1] = ')' then (decr depth; i := !i + 2)
        else (if !depth = 0 then Buffer.add_char b line.[!i]; incr i)
      done;
      Buffer.contents b)
    lines

let%test "code_lines blanks comments across lines, nesting included" =
  code_lines [| "let x = 1 (* a [@cron] (* nested *)"; "  still [@cron] *) let[@cron \"0 3 * * *\"] f () = ()" |]
  = [| "let x = 1 "; " let[@cron \"0 3 * * *\"] f () = ()" |]

(* a test file: one in a test folder ([test/], [tests/], [browser_test/]) or named
   [*_test.ml] — never an implementation that merely starts with "test" ([cli/dev/test_worker.ml]) *)
let is_test_path rel_path =
  let segments = String.split_on_char '/' rel_path in
  let dirs = match List.rev segments with _ :: d -> d | [] -> [] in
  let test_dir d = d = "test" || d = "tests" || starts_with d "test_" || Filename.check_suffix d "_test" in
  List.exists test_dir dirs || Filename.check_suffix rel_path "_test.ml"

let%test "test files are told by their folder or their name" =
  is_test_path "fennec/pulse/app/test/test_collection.ml" && is_test_path "fennec/ddp/test/test_ddp.ml"
  && is_test_path "examples/site/test/http/greet_test.ml" && is_test_path "examples/shop/web/cart_test.ml"
  && (not (is_test_path "cli/dev/test_worker.ml")) && not (is_test_path "fennec/pulse/app/fennec_pulse_app.ml")

(* a test in the code, or a fixture of one: from its line to the next binding that stands as far left as it does *)
let inline_test_lines (lines : string array) =
  let starts l = List.exists (starts_with l) in
  let opens l = starts l [ "let%test"; "let%prop"; "let%golden"; "let%expect_test"; "let%fixture"; "module%fixture"; "type%fixture"; "exception%fixture" ] in
  let binding l = starts l [ "let"; "and "; "module"; "type"; "open "; "external "; "exception"; "include "; "end" ] in
  let inside = ref None in
  Array.map
    (fun line ->
      let said = String.trim line in
      if said <> "" then begin
        let depth = String.index line said.[0] in
        match !inside with
        | Some test when depth > test || not (binding said) -> ()
        | _ -> inside := if opens said then Some depth else None
      end;
      !inside <> None)
    lines

let%test "a window inside a let%test is a test, the code around it isn't" =
  inline_test_lines [| "let make () ="; "  on_key f"; ""; "let%test \"keys\" ="; "  on_key g;"; "  true"; "let other = 1" |]
  = [| false; false; false; true; true; true; false |]

let%test "nor is a test of a module inside of it an example, or a fixture" =
  inline_test_lines [| "module Id = struct"; "  let id () = 1"; "  let%test_unit \"one\" ="; "    let n = id () in"; "    check n"; "  let more = 2"; "  module%fixture F = struct"; "    let x = 1"; "  end"; "end" |]
  = [| false; false; true; true; true; false; true; true; false; false |]

let evidence_of_file ?(syntax = []) ~root mention_index file =
  match read_file file with
  | None -> []
  | Some text ->
    let rel_path = rel ~root file in
    if Filename.check_suffix rel_path ".pp.ml"
       || Filename.check_suffix rel_path ".mlx.ml"
       || Filename.basename rel_path = "assets.ml"
       || Filename.basename rel_path = "routes.ml"
       || Filename.basename rel_path = "paths.ml"
       || Filename.basename rel_path = "wiring.ml"
       || str_contains rel_path "/_client/"
    then []
    else
    let package = package_of_path rel_path in
    let test_file = is_test_path rel_path in
    let lines = String.split_on_char '\n' text |> Array.of_list in
    let inline_test = inline_test_lines lines in
    let code = if syntax = [] then lines else code_lines lines in
    (* every line is in six windows: what depends on it alone is worked out once *)
    let words = Array.map Normalize.code_words lines in
    let scored = Array.map2 (fun line words -> (line, lazy (label_score mention_index line words))) lines words in
    let rec loop line_no acc = function
      | idx when idx >= Array.length lines -> List.rev acc
      | idx ->
        let line = Array.get lines idx in
        let kind = if test_file || inline_test.(idx) then Test else Example in
        let syntax_hit = syntax_mentions syntax (Array.get code idx) in
        let scope = if starts_with rel_path "examples/" then None else Some package in
        let apis_hit = syntax_hit @ first_api_mentions ?scope mention_index (List.concat (window words idx)) in
        let interesting =
          apis_hit <> []
          || str_contains line "let%test"
          || str_contains line "let%http"
          || str_contains line "let%browser"
          || str_contains line "let%system"
          || str_contains line "Router.page"
          || str_contains line "pipe_matched"
        in
        let acc =
          if interesting && not (str_contains line "GENERATED") then
            (* a syntax use is labelled by the line that uses it *)
            let label = if syntax_hit <> [] then label_near line else label_from_window line (List.map (fun (line, score) -> (line, Lazy.force score)) (window scored idx)) in
            {
              id = evidence_id (evidence_kind_to_string kind) rel_path label line;
              kind;
              package;
              label;
              text = String.concat "\n" (window lines idx);
              apis = apis_hit;
              source = Source_ref.make ~path:rel_path ~line:line_no ();
            }
            :: acc
          else acc
        in
        loop (line_no + 1) acc (idx + 1)
    in
    loop 1 [] 0

let route_evidence ~root file =
  let rel_path = rel ~root file in
  let rec of_an_app = function
    | "web" :: "apps" :: _ :: (_ :: _ as file) -> Fur_tools.Routes.segments (String.concat "/" file)
    | _ :: rest -> of_an_app rest
    | [] -> None
  in
  match of_an_app (String.split_on_char '/' rel_path) with
  | None -> None
  | Some page ->
    let path = Fur_tools.Routes.pattern page and name = Fur_tools.Routes.name page in
    Some
      {
        id = evidence_id "route" rel_path name path;
        kind = Route;
        package = "fennec";
        label = Printf.sprintf "%s -> %s" rel_path path;
        text =
          (* a [:param] segment makes a dynamic route; a trailing [*] a catch-all one *)
          Printf.sprintf "%s builds typed path %s%s" path name
            (if str_contains path ":" then " for a dynamic route with a param"
             else if str_contains path "*" then " for a catch-all route"
             else "");
        apis = [ "api:Fur.Router" ];
        source = Source_ref.make ~path:rel_path ~line:1 ~generated:true ();
      }

let doc_evidence items =
  List.filter_map
    (fun item ->
      match item.doc with
      | None -> None
      | Some doc when str_contains doc "{@ocaml" ->
        Some
          {
            id = evidence_id "doctest" item.source.path item.path doc;
            kind = Doctest;
            package = item.package;
            label = "doc example for " ^ item.path;
            text = doc;
            apis = [ item.id ];
            source = item.source;
          }
      | Some doc when str_contains (String.lowercase_ascii doc) "must" || str_contains (String.lowercase_ascii doc) "raise" ->
        Some
          {
            id = evidence_id "hazard" item.source.path item.path doc;
            kind = Hazard;
            package = item.package;
            label = "constraint for " ^ item.path;
            text = doc;
            apis = [ item.id ];
            source = item.source;
          }
      | _ -> None)
    items

let packages (items : public_item list) =
  let names = List.sort_uniq String.compare (List.map (fun (i : public_item) -> i.package) items) in
  List.map
    (fun name ->
      let corpus =
        items
        |> List.filter (fun (i : public_item) -> i.package = name)
        |> List.map (fun (i : public_item) -> i.path ^ Option.value i.doc ~default:"")
        |> String.concat "\n"
      in
      { name; version = "0.0.1"; digest = digest_string corpus })
    names

let api_text (i : public_item) =
  String.concat " "
    [
      i.path;
      kind_to_string i.kind;
      i.package;
      i.library;
      Option.value i.signature ~default:"";
      Option.value i.doc ~default:"";
      i.source.path;
    ]

let api_index public_items =
  let postings = Normalize.Table.create 2048 in
  List.iteri
    (fun idx item ->
      Normalize.query (api_text item)
      |> List.iter (fun term ->
             let current = Option.value (Normalize.Table.find_opt postings term) ~default:[] in
             Normalize.Table.replace postings term (idx :: current)))
    public_items;
  Normalize.Table.fold
    (fun term refs acc -> { term; refs = List.rev refs |> Array.of_list } :: acc)
    postings []
  |> List.sort (fun a b -> String.compare a.term b.term)

let evidence_text (e : evidence) =
  String.concat " "
    [ e.label; e.text; e.package; evidence_kind_to_string e.kind; e.source.path; String.concat " " e.apis ]

let evidence_index evidence =
  let postings = Normalize.Table.create 2048 in
  List.iteri
    (fun idx ev ->
      Normalize.query (evidence_text ev)
      |> List.iter (fun term ->
             let current = Option.value (Normalize.Table.find_opt postings term) ~default:[] in
             Normalize.Table.replace postings term (idx :: current)))
    evidence;
  Normalize.Table.fold
    (fun term refs acc -> { term; refs = List.rev refs |> Array.of_list } :: acc)
    postings []
  |> List.sort (fun a b -> String.compare a.term b.term)

let api_evidence_index evidence =
  let postings = Normalize.Table.create 2048 in
  List.iteri
    (fun idx ev ->
      ev.apis
      |> List.iter (fun api ->
             let current = Option.value (Normalize.Table.find_opt postings api) ~default:[] in
             Normalize.Table.replace postings api (idx :: current)))
    evidence;
  Normalize.Table.fold
    (fun term refs acc -> { term; refs = List.rev refs |> Array.of_list } :: acc)
    postings []
  |> List.sort (fun a b -> String.compare a.term b.term)

let item_preference (i : public_item) =
  let kind =
    match i.kind with
    | Value -> 5
    | Module -> 4
    | Module_type -> 3
    | Command | Syntax -> 5
    | Type -> 2
    | Exception -> 1
  in
  let documented = match i.doc with Some doc when String.trim doc <> "" -> 2 | _ -> 0 in
  let facade =
    if str_contains i.path "Fennec." || str_contains i.path "Fur." || str_contains i.path "Pulse." || str_contains i.path "Hunt." then 1
    else 0
  in
  kind + documented + facade

(* a facade's documented alias of a module ([(** … *) module Audit = Accounts_audit]) — the line written
   for the PUBLIC path *)
let documented_alias (i : public_item) =
  i.kind = Module && i.signature = Some "module" && (match i.doc with Some d -> String.trim d <> "" | None -> false)

let dedupe_public_items items =
  items
  |> List.sort (fun (a : public_item) (b : public_item) ->
         let by_id = compare a.id b.id in
         if by_id <> 0 then by_id else compare (item_preference b) (item_preference a))
  |> (* one id, one item: the preferred one — but a module re-rooted under the facade that aliases it is
        the same module twice, and the facade's own doc line says what it is FOR userland; the file's
        header describes it from inside ("this module defines the shared vocabulary…") *)
  let rec merge = function
    | (a : public_item) :: (b : public_item) :: rest when a.id = b.id ->
      let kept =
        match (documented_alias a, documented_alias b) with
        | false, true -> { a with doc = b.doc }
        | true, false -> { b with doc = a.doc }
        | _ -> a
      in
      merge (kept :: rest)
    | a :: rest -> a :: merge rest
    | [] -> []
  in
  merge

let%test "a facade's alias doc names the re-rooted module it re-exports" =
  let item signature doc =
    { id = "api:Fennec.Accounts.Audit"; package = "fennec"; library = "l"; path = "Fennec.Accounts.Audit"; kind = Module;
      signature = Some signature; doc = Some doc; source = Source_ref.make ~path:"x.mli" ~line:1 () }
  in
  match dedupe_public_items [ item "module" "Who changed what."; item "module : sig ..." "This module defines events." ] with
  | [ i ] -> i.doc = Some "Who changed what." && i.signature = Some "module : sig ..."
  | _ -> false

let parent_paths path =
  match String.split_on_char '.' path with
  | [] | [ _ ] -> []
  | parts ->
    let rec go acc prefix = function
      | [] | [ _ ] -> List.rev acc
      | part :: rest ->
        let prefix = match prefix with "" -> part | p -> p ^ "." ^ part in
        go (prefix :: acc) prefix rest
    in
    go [] "" parts

let parent_module_items items =
  let existing = Normalize.Table.create (List.length items) in
  List.iter (fun (i : public_item) -> Normalize.Table.replace existing i.path ()) items;
  let parents = Normalize.Table.create 128 in
  List.iter
    (fun (child : public_item) ->
      parent_paths child.path
      |> List.iter (fun path ->
             if not (Normalize.Table.mem existing path || Normalize.Table.mem parents path) then
               Normalize.Table.replace parents path
                 {
                   id = "api:" ^ path;
                   package = child.package;
                   library = child.library;
                   path;
                   kind = Module;
                   signature = Some "module : sig ...";
                   doc = Some (path ^ " public surface");
                   source = child.source;
                 }))
    items;
  Normalize.Table.fold (fun _ item acc -> item :: acc) parents []

(* a ppx accepts syntax its source does not document — discover would not know it exists *)
exception Undocumented_syntax of string list

(* The module aliases an interface declares — [module Mail = Fennec_mail] → ("Mail", "Fennec_mail"),
   [module Accounts = Fennec_accounts.Accounts] → ("Accounts", "Fennec_accounts.Accounts"). Only a plain
   [module A = Path] line; a signature ([module A : …]) is indexed from the interface itself. *)
(* index the names userland WRITES: a FACADE ([Fennec], [Paw], …) that aliases another library's module
   ([module Mail = Fennec_mail], [module Sift = Sift]) re-roots that library's items under itself —
   [Fennec.Mail.send], the path an app compiles, not [Fennec_mail.send]. Read off the facades' own alias
   lines; no table to keep in sync. A same-library alias ([Paw]'s [module Conn = Conn]) is the wrapper's
   own submodule, indexed as such already; an internal module's alias ([Accounts_mailer.Mail]) names
   nothing userland writes. *)
(* A point-free alias ([Paw.cookie = Conn.cookie]) IS its target: it takes the target's signature, and
   the target's doc (keeping its own only when the target has none). The target is named relative to the
   alias's module, so it is looked up from the innermost enclosing module outward. *)
let resolve_value_aliases (items : public_item list) =
  let by_path = Normalize.Table.create 4096 in
  List.iter (fun (i : public_item) -> Normalize.Table.replace by_path i.path i) items;
  List.map
    (fun (i : public_item) ->
      match Doc_extract.alias_target i with
      | None -> i
      | Some target ->
        let rec scopes = function [] -> [ [] ] | segs -> segs :: scopes (List.rev (List.tl (List.rev segs))) in
        let enclosing = match List.rev (String.split_on_char '.' i.path) with _ :: m -> List.rev m | [] -> [] in
        let resolved =
          List.find_map
            (fun scope -> Normalize.Table.find_opt by_path (String.concat "." (scope @ [ target ])))
            (scopes enclosing)
        in
        (match resolved with
         | Some (t : public_item) ->
           { i with signature = t.signature; doc = (match t.doc with Some _ -> t.doc | None -> i.doc) }
         | None -> i))
    items

let%test "an alias takes its target's signature and doc" =
  let item path signature doc =
    { id = "api:" ^ path; package = "p"; library = "l"; path; kind = Value; signature = Some signature; doc;
      source = Source_ref.make ~path:"x.mli" ~line:1 () }
  in
  match
    resolve_value_aliases
      [ item "Paw.cookie" "val cookie = Conn.cookie" (Some "Reads.");
        item "Paw.Conn.cookie" "val cookie : t -> string -> string option" (Some "Read a request cookie.") ]
  with
  | a :: _ -> a.signature = Some "val cookie : t -> string -> string option" && a.doc = Some "Read a request cookie."
  | [] -> false

let reroot_aliased_once (inputs : interface_input list) =
  let aliases =
    List.concat_map
      (fun (i : interface_input) ->
        if not (is_entry_point (i.root ^ ".")) then []
        else
          match read_file i.file with
          | Some text ->
            List.filter_map
              (fun (a, b) ->
                (* another library of the SAME package: a facade re-exporting another package's module
                   ([module Bson = Bson] in accounts.mli) doesn't own it — it keeps its package's home *)
                let target (j : interface_input) =
                  j.library <> i.library && j.package = i.package && (j.root = b || starts_with j.root (b ^ "."))
                in
                if List.exists target inputs then Some (b, i.root ^ "." ^ a) else None)
              (Doc_extract.module_aliases text)
          | None -> [])
      inputs
  in
  List.map
    (fun (i : interface_input) ->
      (* an input already under a public entry point ([Paw.…]) keeps its home: a facade that aliases it
         ([module Paw = Paw] inside accounts.mli) re-exports it, it doesn't move it *)
      match if is_entry_point (i.root ^ ".") then None else List.find_opt (fun (b, _) -> i.root = b || starts_with i.root (b ^ ".")) aliases with
      | Some (b, facade) -> { i with root = facade ^ String.sub i.root (String.length b) (String.length i.root - String.length b) }
      | None -> i)
    inputs

(* to a fixpoint: a facade re-rooted under another ([Fennec.Accounts = Fennec_accounts]) is an entry
   point in its own right, and its own aliases ([Roles = Accounts_roles]) re-root the next level down —
   so [Fennec.Accounts.Roles.policy], never the internal [Accounts_roles.policy]. Bounded: a cycle of
   aliases cannot spin. *)
let reroot_aliased inputs =
  let rec go n inputs =
    let next = reroot_aliased_once inputs in
    if n = 0 || List.for_all2 (fun (a : interface_input) (b : interface_input) -> a.root = b.root) inputs next then next
    else go (n - 1) next
  in
  go 8 inputs

(* The example apps are read from the SOURCE tree (dune's [DUNE_SOURCEROOT]), not the build tree: their
   build dirs hold generated modules ([wiring.ml], [routes.ml], the [_client] mirrors) whose rules run the
   fennec binary this snapshot is linked into — depending on them is a cycle, and reading them unasked is
   staleness. {!examples_digest} is what the snapshot rule depends on instead: a cheap always-run stage
   whose unchanged output lets dune skip this generator (early cutoff), while any example edit reruns it. *)
let source_root ~root =
  match Sys.getenv_opt "DUNE_SOURCEROOT" with
  | Some s when Sys.file_exists (Filename.concat s "examples") -> s
  | _ -> root

let example_sources ~src =
  List.sort compare (collect [] (Filename.concat src "examples") ".ml" @ collect [] (Filename.concat src "examples") ".mlx")

(** [examples_digest ~root] — one digest over every example source (path + contents) *)
let examples_digest ~root =
  let src = source_root ~root in
  example_sources ~src
  |> List.map (fun f -> rel ~root:src f ^ "\000" ^ Option.value (read_file f) ~default:"")
  |> String.concat "\001" |> Digest.string |> Digest.to_hex

let build ~root ~hunt ~paw ~fur ~burrow =
  let src = source_root ~root in
  let inputs = (interface_inputs ~root @ sift_inputs ~root ~dir:burrow |> reroot_aliased) @ hunt_inputs ~dir:hunt @ paw_inputs ~dir:paw @ fur_inputs ~dir:fur in
  (* a file as the index names it: from the repository's root, and those of the other packages under their names *)
  let rel ~root file =
    let packages = [ ("hunt", hunt); ("paw", paw); ("fur", fur); ("burrow", burrow) ] in
    match List.find_opt (fun (_, dir) -> String.starts_with ~prefix:(dir ^ "/") file) packages with
    | Some (package, dir) -> package ^ "/" ^ rel ~root:dir file
    | None -> rel ~root file
  in
  (* every functor's result signature, per library: an [include module type of Driver.Make (X)] in one of
     the library's interfaces expands to it *)
  let functors =
    List.concat_map
      (fun (i : interface_input) ->
        match read_file i.file with
        | None -> []
        | Some contents ->
          List.map (fun (name, r) -> ((i.library, name), r)) (Doc_extract.functor_results ~file:(rel ~root i.file) ~contents))
      (* hunt's public interfaces include signatures from those beside them *)
      (List.filter_map
         (fun f -> if Filename.check_suffix f ".mli" then Some { package = "hunt"; library = "hunt"; root = ""; file = Filename.concat hunt f } else None)
         (Array.to_list (entries_of hunt))
       @ inputs)
  in
  let public_items : public_item list =
    inputs
    |> List.concat_map (fun (i : interface_input) ->
           match read_file i.file with
           | None -> []
           | Some contents ->
             let file = rel ~root i.file in
             let functors name = List.assoc_opt (i.library, name) functors in
             Doc_extract.parse_interface ~functors ~package:i.package ~library:i.library ~root:i.root ~file ~contents ())
    |> with_models |> dedupe_public_items
  in
  let public_items =
    public_items @ parent_module_items public_items |> dedupe_public_items |> resolve_value_aliases
  in
  (* the `fennec` commands: a task like "resize an image" is answered by a tool, not an API *)
  let command_items, command_evidence =
    match read_file (Filename.concat root "cli/fennec.ml") with
    | Some contents -> Cli_commands.extract ~file:"cli/fennec.ml" ~contents
    | None -> ([], [])
  in
  let public_items = public_items @ command_items in
  (* the ppx surface: what each [.ppx] library documents, failing the build on what it accepts undocumented *)
  let syntax_items, syntax_evidence, undocumented =
    collect [] root "dune"
    |> List.filter_map (fun dune ->
           match read_file dune with
           | Some text -> (
             match public_name_of_dune text with
             | Some pub when str_contains pub ".ppx" -> Some (Filename.dirname dune, pub)
             | _ -> None)
           | None -> None)
    |> List.append [ (Filename.concat hunt "ppx/rules", "hunt.ppx"); (Filename.concat fur "ppx/rules", "fur.ppx"); (Filename.concat burrow "ppx/rules", "fennec.pulse.sift.ppx") ]
    |> List.concat_map (fun (dir, pub) ->
           collect_direct dir ".ml"
           (* Fennec's own [@@deriving collection] stands on this one, and says what an app has of it *)
           |> List.filter (fun file -> file <> Filename.concat burrow "ppx/rules/collection.ml")
           |> List.sort compare
           |> List.map (fun file ->
                  let rel_file = rel ~root file in
                  match read_file file with
                  | None -> ([], [], [])
                  | Some contents ->
                    let items, evidence, missing =
                      Ppx_syntax.extract ~package:(package_of_path rel_file) ~library:pub ~file:rel_file ~contents
                    in
                    (items, evidence, List.map (fun n -> rel_file ^ ": " ^ n) missing)))
    |> List.fold_left (fun (i, e, m) (i', e', m') -> (i @ i', e @ e', m @ m')) ([], [], [])
  in
  if undocumented <> [] then raise (Undocumented_syntax undocumented);
  let public_items = public_items @ syntax_items in
  let syntax_tokens = List.map (fun (i : public_item) -> (Ppx_syntax.usage_token i.path, i.id)) syntax_items in
  let example_files = collect [] (Filename.concat root "fennec") ".ml" in
  (* source windows MENTION APIs; a command is not called from OCaml, and its words ("fennec build"
     normalizes to just "fennec" — build/add/make are stop-words) would credit every window naming the
     framework as using it. Commands carry their own evidence: their man-page examples. *)
  let mention_index = build_mention_index (List.filter (fun (i : public_item) -> not (is_surface_item i.kind)) public_items) in
  let evidence =
    List.concat_map (evidence_of_file ~syntax:syntax_tokens ~root mention_index) example_files
    @ List.concat_map (evidence_of_file ~syntax:syntax_tokens ~root:src mention_index) (example_sources ~src)
    @ List.filter_map (route_evidence ~root:src) (collect [] (Filename.concat src "examples/site/web/apps") ".mlx")
    @ doc_evidence public_items
    @ command_evidence
    @ syntax_evidence
  in
  let evidence = List.sort_uniq (fun (a : evidence) (b : evidence) -> compare a.id b.id) evidence in
  {
    schema_version = Snapshot.schema_version;
    generated_at = "build";
    packages = packages public_items;
    public_items;
    api_index = api_index public_items;
    evidence;
    evidence_index = evidence_index evidence;
    api_evidence_index = api_evidence_index evidence;
  }

let ocaml_string_literal s = Printf.sprintf "%S" s

(* The release build's [snapshot_data.ml]: the blob (see {!Snapshot_codec.pack}) embedded as a literal, so
   the shipped binary is one self-contained file. The loader inflates once at startup (~60 ms, measured).
   A dev build links a loader that reads the same blob from disk instead ({!Snapshot_codec.load_installed}). *)
let emit_embedded blob =
  let blob = Snapshot_codec.(compress ~tight:true (decompress blob)) in
  Printf.printf "let snapshot () = Fennec_discover_core.Snapshot_codec.unpack %s\n" (ocaml_string_literal blob)
