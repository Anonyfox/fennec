(* Find THE server in a dune project, with no config and no folder conventions.

   The identity of "the server" is not a filename or a directory — it is the single place that
   calls [Fennec.serve]. Any number of modules may LINK fennec (libraries, helpers, tests), but
   exactly one executable STARTS the server. So we ask dune for the project's executables and
   their own source files (via [dune describe], dune's supported machine interface), and pick the
   executable whose sources call [Fennec.serve]. Zero or more than one is an error with a clean
   message — the same invariant the runtime enforces ({!Fennec.serve} refuses a second call).

   Robustness: paths come from dune (not guessed), the scope is the cwd subtree or the next folder above
   it with a server (so running anywhere in an app finds that app), and the artifact path is derived from
   dune's own layout. The textual
   serve-call scan is a heuristic for discovery only; correctness is guaranteed at runtime. *)

open Csexp

let module_impls rec_ : string list =
  match field "modules" rec_ with
  | Some (List mods) ->
    List.filter_map (fun m -> match field "impl" m with Some (List [ Atom p ]) -> Some p | _ -> None) mods
  | _ -> []

(* ---- the search ---- *)

type t = { root : string; name : string; src_dir : string; home : string; exe : string; targets : string list; workspace : Csexp.t }

let contains hay needle =
  let lh = String.length hay and ln = String.length needle in
  let rec go i = i + ln <= lh && (String.sub hay i ln = needle || go (i + 1)) in
  ln = 0 || go 0

(* strip OCaml [(* *)] comments (nested), ["…"] string literals AND [{tag|…|tag}] raw strings, so
   a mention of serve in a doc-comment or a (possibly raw) manpage/SQL string is NOT mistaken for
   a call. A small scanner, not a full lexer, but enough to tell code from prose. *)
let strip_noise (s : string) : string =
  let n = String.length s in
  let b = Buffer.create n in
  let i = ref 0 and depth = ref 0 and in_str = ref false in
  while !i < n do
    let c = s.[!i] in
    if !depth > 0 then
      if c = '(' && !i + 1 < n && s.[!i + 1] = '*' then (incr depth; i := !i + 2)
      else if c = '*' && !i + 1 < n && s.[!i + 1] = ')' then (decr depth; i := !i + 2)
      else incr i
    else if !in_str then
      if c = '\\' && !i + 1 < n then i := !i + 2
      else if c = '"' then (in_str := false; incr i)
      else incr i
    else if c = '(' && !i + 1 < n && s.[!i + 1] = '*' then (incr depth; i := !i + 2)
    else if c = '"' then (in_str := true; incr i)
    else if c = '\'' && !i + 2 < n && s.[!i + 1] <> '\\' && s.[!i + 2] = '\'' then i := !i + 3 (* 'x' *)
    else if c = '{' && (let j = ref (!i + 1) in while !j < n && s.[!j] >= 'a' && s.[!j] <= 'z' do incr j done; !j < n && s.[!j] = '|') then (
      (* {tag|raw string|tag} — skip to the matching close *)
      let j = ref (!i + 1) in
      while !j < n && s.[!j] >= 'a' && s.[!j] <= 'z' do incr j done;
      let close = "|" ^ String.sub s (!i + 1) (!j - !i - 1) ^ "}" in
      let lc = String.length close and k = ref (!j + 1) and found = ref false in
      while (not !found) && !k + lc <= n do
        if String.sub s !k lc = close then found := true else incr k
      done;
      i := if !found then !k + lc else n)
    else (Buffer.add_char b c; incr i)
  done;
  Buffer.contents b

(* does [word] occur in [code] as a standalone identifier token (boundaries are non-identifier
   chars), so "serve" matches a call but "preserve" / "self_serve" do not *)
let is_ident_char c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') || c = '_' || c = '.'

let calls_word (code : string) (word : string) : bool =
  let lh = String.length code and lw = String.length word in
  let rec go i =
    if i + lw > lh then false
    else if String.sub code i lw = word && (i = 0 || not (is_ident_char code.[i - 1])) && (i + lw >= lh || not (is_ident_char code.[i + lw])) then true
    else go (i + 1)
  in
  lw > 0 && go 0

(* does this source start a server? [Fennec.serve] is the qualified call; the aliased form
   ([open Fennec] then a bare [serve] applied to anything) is accepted too. Scanned on code only
   (comments/strings stripped). Discovery heuristic — the runtime ({!Fennec.serve}) is the
   actual guarantee, so we lean toward catching real call shapes (e.g. [serve ~port], [serve app]). *)
let calls_serve (src : string) : bool =
  let code = strip_noise src in
  contains code "Fennec.serve" || (contains code "open Fennec" && calls_word code "serve")

(* ──── tests: calls_serve ──── *)

let%test "qualified Fennec.serve" =
  calls_serve "let () = Fennec.serve [ ep ]"

let%test "open Fennec then bare serve" =
  calls_serve "open Fennec\nlet () = serve ~port:8200 [ ep ]"

let%test "open Fennec.App then serve" =
  calls_serve "open Fennec.App\nlet () = serve [ ep ]"

let%test "preserve is not serve" =
  not (calls_serve "let xs = preserve_order items")

let%test "self_serve is not serve" =
  not (calls_serve "open Fennec\nlet self_serve = 1")

let%test "serve in a comment is not a call" =
  not (calls_serve "open Fennec\n(* remember to serve *)\nlet () = ()")

let%test "serve in a string is not a call" =
  not (calls_serve "open Fennec\nlet s = \"please serve\"")

let%test "serve in a {|raw string|} is not a call" =
  not (calls_serve "open Fennec\nlet s = {|serve|}")

let%test "merely linking Fennec is not starting it" =
  not (calls_serve "open Fennec\nlet app = Endpoint.get \"/\" h")

let%test "no mention of serve at all" =
  not (calls_serve "let () = print_endline \"hi\"")

let strip_build p =
  let pfx = "_build/default/" in
  if contains p pfx && String.length p >= String.length pfx && String.sub p 0 (String.length pfx) = pfx then
    String.sub p (String.length pfx) (String.length p - String.length pfx)
  else p

(* Dune knows which inline runners exist even before their first build. *)
let inline_test_libraries = function
  | List tests -> List.filter_map (fun test ->
      match field "enabled" test, field "name" test, field "source_dir" test, field "target" test with
      | Some (Atom "true"), Some (Atom lib), Some (Atom dir), Some (Atom alias)
        when String.starts_with ~prefix:"@" alias &&
             Filename.basename (String.sub alias 1 (String.length alias - 1)) = "runtest-" ^ lib ->
        Some (dir, lib)
      | _ -> None) tests
  | _ -> []

(* in the describe dir: lock-free while the dev loop's watch runs (runners are re-discovered when a
   library joins the graph) *)
let describe_tests ~root = Build_dir.describe [ "tests"; "--root"; root ]

let inline_tests_of (described : Command.ended) =
  if Command.succeeded described then try Some (inline_test_libraries (parse described.out)) with Failure _ -> None else None

let inline_tests ~root = inline_tests_of (Build_dir.ask ~root [ "tests"; "--root"; root ])

let%test "inline runner discovery excludes disabled and conventional tests" =
  let entry enabled target = List [List [Atom "enabled"; Atom enabled]; List [Atom "name"; Atom "cards"];
    List [Atom "source_dir"; Atom "web"]; List [Atom "target"; Atom target]] in
  inline_test_libraries (List [entry "true" "@web/runtest-cards"; entry "false" "@web/runtest-cards";
    entry "true" "_build/default/web/cards.exe"]) = ["web","cards"]

(* cwd relative to the workspace root ("" when at the root); None if cwd is outside root *)
let cwd_rel ~root =
  let cwd = Sys.getcwd () in
  if cwd = root then Some ""
  else
    let pfx = root ^ "/" in
    if String.length cwd > String.length pfx && String.sub cwd 0 (String.length pfx) = pfx then
      Some (String.sub cwd (String.length pfx) (String.length cwd - String.length pfx))
    else None

let under ~scope dir = scope = "" || dir = scope || (String.length dir > String.length scope && String.sub dir 0 (String.length scope + 1) = scope ^ "/")

(* the servers below this folder or, where there are none, below the next one above it that has some; with that folder *)
let rec nearest ~scope servers =
  match List.filter (fun (_, dir) -> under ~scope dir) servers with
  | [] when scope <> "" -> nearest servers ~scope:(match Filename.dirname scope with "." -> "" | above -> above)
  | found -> (scope, found)

let%test "from any folder of an app it is the app's server, and from the folder of several it is all of them" =
  let blog = ("server", "examples/blog") and shop = ("server", "examples/shop") in
  let from scope = nearest ~scope [ blog; shop ] in
  from "examples/blog" = ("examples/blog", [ blog ]) && from "examples/blog/web/components" = ("examples/blog", [ blog ])
  && from "examples" = ("examples", [ blog; shop ]) && from "docs" = ("", [ blog; shop ])

let%test "a server in a folder of its own is the project's, whose tests are beside it" =
  let project = [ ("server", "bin") ] in
  List.for_all (fun scope -> nearest ~scope project = ("", project)) [ ""; "web"; "web/components"; "test/http" ]
  && nearest ~scope:"web" [ ("server", ".") ] = ("", [ ("server", ".") ]) && nearest ~scope:"web" [] = ("", [])

(* It is asked in a folder of its own, where nothing is built. What it names there is built in dune's. *)
let rec as_built ~prefix = function
  | List all -> List (List.map (as_built ~prefix) all)
  | Atom path when String.starts_with ~prefix path ->
    let known = String.length prefix in
    Atom ("_build/default/" ^ String.sub path known (String.length path - known))
  | other -> other

let%test "what dune names in the folder that it is asked in is where it gets built" =
  as_built ~prefix:"/ws/_build/describe.noindex/default/" (List [ Atom "impl"; Atom "/ws/_build/describe.noindex/default/web/a.ml"; Atom "/ws/x" ])
  = List [ Atom "impl"; Atom "_build/default/web/a.ml"; Atom "/ws/x" ]

let describe () =
  Result.bind (Build_dir.here ()) @@ fun root ->
  let described = Build_dir.ask ~root [ "workspace" ] in
  (* separate "dune itself failed" (a dune file with a mistake, no dune) from "dune ran but we couldn't
     parse it" (a dune version whose `describe` shape we don't understand) — the fixes differ. *)
  if not (Command.succeeded described) then Error ("dune could not read this project (`dune describe`):\n\n" ^ String.trim described.err)
  else match parse described.out with
    | workspace -> Ok (as_built ~prefix:(Build_dir.describe_prefix ~root) workspace)
    | exception Failure _ -> Error "could not parse `dune describe` output — unsupported dune version?"

(* every executable whose source calls Fennec.serve, by its name and its source folder *)
let servers ~root workspace =
  records "executables" workspace
  |> List.filter_map (fun executables ->
         let sources = List.map strip_build (module_impls executables) in
         let serves source =
           match In_channel.with_open_bin (Filename.concat root source) In_channel.input_all with
           | text -> calls_serve text
           | exception Sys_error _ -> false
         in
         match atoms "names" executables, sources with
         | name :: _, first :: _ when List.exists serves sources -> Some (name, Filename.dirname first)
         | _ -> None)
  |> List.sort_uniq compare

(* find the single server executable in or around the cwd, or a clean error message *)
let find () : (t, string) result =
  let ( let* ) = Result.bind in
  let* _ = Build_dir.here () in
  let* workspace = describe () in
  let* root = match atom "root" workspace with "" -> Error "could not determine the dune workspace root" | root -> Ok root in
  let* scope = Option.to_result ~none:"current directory is outside the dune workspace" (cwd_rel ~root) in
  match nearest ~scope (servers ~root workspace) with
  | app, [ (name, src_dir) ] ->
    (* the server's BYTECODE keeps dev cycles fast: no native codegen, no C relinking per edit. The caller
       adds the served web root's target, and together they rebuild the SSR server AND the client bundle, but
       NOT the directory's native server.exe, whose ocamlopt pass is pure waste in a bytecode dev loop. *)
    Ok
      { root; name; src_dir; workspace;
        home = (if app = "" then root else Filename.concat root app);
        exe = Printf.sprintf "%s/_build/default/%s/%s.bc" root src_dir name;
        targets = [ Printf.sprintf "%s/%s.bc" src_dir name ] }
  | _, [] ->
    (* this is a discovery HEURISTIC (a textual scan); a real server can be missed (e.g. it calls serve
       through a module alias). So don't assert the user didn't call serve — say what we looked for, and
       point at the explicit escape hatch that skips discovery. *)
    Error
      "no executable that calls Fennec.serve was found.\n\
       If yours does (e.g. via a module alias, or `open Fennec.App`), run it explicitly:\n\
      \  fennec dev path/to/server.bc   (the built bytecode under _build/default/…)"
  | _, several ->
    Error
      (Printf.sprintf
         "more than one executable calls Fennec.serve:\n%s\n\
          Run it in the folder of the app you mean. One app has one executable that starts its server."
         (String.concat "\n" (List.map (fun (name, folder) -> Printf.sprintf "  - %s (%s)" name folder) several)))
