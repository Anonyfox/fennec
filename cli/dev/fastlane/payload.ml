(* What a harness tells its hook: the JSON on its standard input, formatted however it pleases (spacing, key order, nesting) and carrying arbitrary text (a Write's whole file
   content). So it is parsed, and a field is looked up by structure: the first [name] key in the tree with the wanted kind of value, the current level before deeper ones (a
   top-level [cwd] wins over a nested namesake). That is what lets one reader serve every harness: Claude nests [file_path] under [tool_input], Cline has no [cwd], only
   [workspaceRoots]. *)

let contains text part =
  let n = String.length part in
  let rec from i = i + n <= String.length text && (String.sub text i n = part || from (i + 1)) in
  from 0

let rec first_field name pick (j : Yojson.Safe.t) =
  match j with
  | `Assoc kvs -> (
    match List.find_map (fun (k, v) -> if k = name then pick v else None) kvs with
    | Some _ as found -> found
    | None -> List.find_map (fun (_, v) -> first_field name pick v) kvs)
  | `List xs -> List.find_map (first_field name pick) xs
  | _ -> None

type t = Yojson.Safe.t

let read text : t = try Yojson.Safe.from_string text with Yojson.Json_error _ -> `Null
let field pick (input : t) name = first_field name pick input
let string = field (function `String s -> Some s | _ -> None)

(* the first entry of an array field — Cline's project root is [workspaceRoots][0] *)
let first_string_of = field (function `List (`String s :: _) -> Some s | _ -> None)

(* the fennec project root for [start]: the nearest ancestor (inclusive) holding a [dune-project], else
   [start] itself. Mirrors the dev server's own root notion, so a hook resolving from an edit's path
   lands on exactly the journal that server writes. *)
let project_root_of ~start =
  let rec go dir =
    if Sys.file_exists (Filename.concat dir "dune-project") then dir
    else
      let parent = Filename.dirname dir in
      if parent = dir then start else go parent
  in
  go start

(* Codex supplies the complete apply_patch command, with paths relative to its
   session cwd: the files it writes, absolute. Read only patch headers, never source text or shell
   arguments. [] for any other tool. *)
let codex_patch_files ~cwd input =
  let open Yojson.Safe.Util in
  try
    if input |> member "tool_name" <> `String "apply_patch" then []
    else
      let patch = input |> member "tool_input" |> member "command" |> to_string in
      String.split_on_char '\n' patch |> List.filter_map (fun line ->
        ["*** Update File: "; "*** Add File: "; "*** Delete File: "; "*** Move to: "]
        |> List.find_map (fun prefix ->
          if not (String.starts_with ~prefix line) then None
          else
            let path = String.trim (String.sub line (String.length prefix) (String.length line - String.length prefix)) in
            if path = "" then None else Some (if Filename.is_relative path then Filename.concat cwd path else path)))
      |> List.sort_uniq String.compare
  with Type_error _ -> []

let codex_patch_root ~cwd input =
  match List.sort_uniq String.compare (List.map (fun p -> project_root_of ~start:(Filename.dirname p)) (codex_patch_files ~cwd input)) with
  | [ root ] -> Some root
  | _ -> None

let folder_of_session input =
  match string input "cwd" with Some cwd -> cwd | None -> Option.value (first_string_of input "workspaceRoots") ~default:(Sys.getcwd ())

(* The project that a hook is about. One hook serves all of them, so it is that of the edited file, wherever the harness was started; else that of the session. The dev server
   has its root from [getcwd], so the links in a path are followed: an edit under /tmp/p is one under /private/tmp/p. *)
let root input =
  let folder_of name = match string input name with Some file when not (Filename.is_relative file) -> Some (Filename.dirname file) | _ -> None in
  let from_file = match folder_of "file_path" with Some folder -> Some folder | None -> folder_of "filePath" in
  let cwd = folder_of_session input in
  let start = match from_file with Some folder -> folder | None -> Option.value (codex_patch_root ~cwd input) ~default:cwd in
  project_root_of ~start:(try Unix.realpath start with Unix.Unix_error _ -> start)

let%fixture with_project f = Hunt_unit.with_files [ ("dune-project", "(lang dune 3.0)"); ("sub/f.ml", "") ] (fun root -> f (Unix.realpath root))

let%test "an edit is of the project of its file, wherever the session is" =
  with_project (fun a ->
      with_project (fun b ->
          let edit file = read (Printf.sprintf {|{"cwd":%S,"tool_input":{"file_path":%S}}|} b file) in
          a <> b && root (edit (a ^ "/sub/f.ml")) = a && root (edit (b ^ "/sub/f.ml")) = b && root (edit "sub/f.ml") = b && root (read (Printf.sprintf {|{"cwd":"%s/sub"}|} a)) = a))

let%test "Cline names its file and its folders otherwise" =
  with_project (fun it ->
      root (read (Printf.sprintf {|{"tool_input":{"filePath":"%s/sub/f.ml"}}|} it)) = it && root (read (Printf.sprintf {|{"workspaceRoots":["%s/sub","/other/x"]}|} it)) = it)

let%test_unit "Codex names its files in the patch, from where it was started" =
  with_project (fun proj ->
    let cwd = Filename.dirname proj in
    let path = Filename.concat (Filename.basename proj) "sub/card.ml" in
    let patch = "*** Begin Patch\n*** Update File: " ^ path ^ "\n@@\n-old\n+new\n*** End Patch" in
    let input = `Assoc [ "tool_name", `String "apply_patch"; "cwd", `String cwd; "tool_input", `Assoc ["command", `String patch]] in
    Hunt_unit.check "the edited project"
      (root input = proj))

let tool input = match string input "tool_name" with Some name -> Some name | None -> string input "toolName"

(* What kind of tool ran. A shell can have written anything or nothing, a read or a search is no question to the dev server. A payload with no tool name is treated as an
   edit (the JSON harnesses scope us by matcher). Shell names are exact, edit names by verb (edit/write/patch/replace/apply/…). *)
let shell_tools = [ "bash"; "shell"; "exec_command"; "local_shell"; "run_shell_command"; "execute_command"; "run_terminal_cmd" ]

let tool_kind input =
  match tool input with
  | None -> `Edit
  | Some t ->
    let n = String.lowercase_ascii t in
    let has s = contains n s in
    if List.mem n shell_tools then `Shell
    else if has "edit" || has "write" || has "patch" || has "replac" || has "apply" || has "new_file" || has "create" || has "modify" then `Edit
    else `Other

let%test_unit "tool_kind: edits, shell runs, and everything else" =
  let chk = Hunt_unit.check in
  let kind name = tool_kind (read (Printf.sprintf {|{"tool_name":%S}|} name)) in
  let kind2 name = tool_kind (read (Printf.sprintf {|{"toolName":%S}|} name)) in
  List.iter (fun n -> chk (n ^ " is an edit") (kind n = `Edit)) [ "write_file"; "Write"; "apply_patch"; "Edit"; "MultiEdit"; "replace" ];
  chk "Cline write_to_file (toolName) is an edit" (kind2 "write_to_file" = `Edit);
  List.iter (fun n -> chk (n ^ " is a shell run") (kind n = `Shell))
    [ "Bash"; "shell"; "exec_command"; "run_shell_command"; "execute_command" ];
  List.iter (fun n -> chk (n ^ " is neither") (kind n = `Other)) [ "read_files"; "run_commands"; "Grep"; "Read" ];
  chk "no tool name in payload → treated as an edit (matcher already scoped us)" (tool_kind (read "{}") = `Edit)

let first_of input names = List.find_map (string input) names

(* that of the harness: the one of a call is none *)
let session input = Option.value (first_of input [ "session_id"; "sessionId"; "conversation_id"; "conversationId" ]) ~default:Desk.anonymous

(* what the hook before a call and the one behind it have in common. Some harnesses tell none: theirs end in their order *)
let call input = Option.value (first_of input [ "tool_use_id"; "toolUseId"; "toolUseID"; "call_id"; "callId" ]) ~default:""

(* the files an edit tool is about to write: the one the payload names, or every file a Codex
   apply_patch names in its headers. None: it can have written anything *)
let edited_files input =
  match List.find_map (fun name -> string input name) [ "file_path"; "filePath"; "path"; "target_file"; "absolute_path" ] with
  | Some file -> [ (if Filename.is_relative file then Filename.concat (folder_of_session input) file else file) ]
  | None -> codex_patch_files ~cwd:(folder_of_session input) input

let%test_unit "a Codex apply_patch records every file its headers name, absolute against the payload cwd" =
  let patch = "*** Begin Patch\n*** Update File: web/a.ml\n@@\n-x\n+y\n*** Add File: /abs/b.ml\n+z\n*** Update File: web/a.ml\n*** End Patch" in
  let input = `Assoc [ "tool_name", `String "apply_patch"; "cwd", `String "/proj"; "tool_input", `Assoc ["command", `String patch]] in
  Hunt_unit.check "both files, once each" (edited_files input = [ "/abs/b.ml"; "/proj/web/a.ml" ]);
  Hunt_unit.check "a named file_path wins" (edited_files (read {|{"tool_name":"Edit","tool_input":{"file_path":"/p/x.ml"}}|}) = [ "/p/x.ml" ]);
  Hunt_unit.check "none named" (edited_files (read {|{"tool_name":"Edit"}|}) = [])

let%test_unit "payload fields are read structurally: any formatting, never from inside a string value" =
  let chk = Hunt_unit.check in
  (* pretty-printed (spaces after colons, newlines) — the shape a formatter-happy harness sends *)
  let spaced = "{\n  \"session_id\": \"real-session\",\n  \"tool_name\": \"Write\",\n  \"tool_input\": {\n    \"file_path\": \"/p/a.ml\",\n    \"content\": \"let x = {|{\\\"session_id\\\":\\\"evil\\\",\\\"file_path\\\":\\\"/evil\\\"}|}\"\n  }\n}" in
  let spaced = read spaced in
  chk "spaced session id" (string spaced "session_id" = Some "real-session");
  chk "the nested file_path, not text inside the content" (string spaced "file_path" = Some "/p/a.ml");
  chk "the session is the real one" (session spaced = "real-session");
  chk "a top-level field wins over a nested namesake"
    (string (read {|{"tool_input":{"cwd":"/nested"},"cwd":"/top"}|}) "cwd" = Some "/top");
  chk "not JSON ⇒ no field (never a crash)" (string (read "not json at all") "cwd" = None)

(* The files of a call as the project has them. One that is not there yet is in a folder that is. *)
let files ~root input =
  let within file =
    let folder, name = (Filename.dirname file, Filename.basename file) in
    let whole = Filename.concat (try Unix.realpath folder with Unix.Unix_error _ -> folder) name and prefix = root ^ "/" in
    if String.starts_with ~prefix whole then Some (String.sub whole (String.length prefix) (String.length whole - String.length prefix)) else None
  in
  List.filter_map within (edited_files input)

let%test "a file is named from the root, and one of another project not at all" =
  with_project (fun it ->
      let edit file = files ~root:it (read (Printf.sprintf {|{"cwd":%S,"tool_input":{"file_path":%S}}|} it file)) in
      edit (it ^ "/sub/new.ml") = [ "sub/new.ml" ] && edit "sub/f.ml" = [ "sub/f.ml" ] && edit "/etc/hosts" = [])
