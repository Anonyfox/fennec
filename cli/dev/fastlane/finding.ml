(* See finding.mli. One problem a verdict reports — a build diagnostic or a failing test — with an
   identity that survives edits around it. A diagnostic's line moves whenever anything above it
   changes; keyed by its line, every edit would make an old error look "new" (and the one it replaced
   look "fixed"). So the key is the file + the message's first line with its numbers blanked — what
   the problem IS, not where it currently sits. *)

type t = { key : string; file : string; text : string; by : string list }

(* the message's first line, digit runs collapsed: "expected 2 arguments (line 12)" and the same
   problem after an edit above it share a key *)
let normalize message =
  let first = match String.split_on_char '\n' (String.trim message) with l :: _ -> String.trim l | [] -> "" in
  let b = Buffer.create (String.length first) in
  let in_digits = ref false in
  String.iter
    (fun c ->
      if c >= '0' && c <= '9' then (if not !in_digits then Buffer.add_char b '#'; in_digits := true)
      else (in_digits := false; Buffer.add_char b c))
    first;
  Buffer.contents b

let of_diagnostic ~file ~message ~text = { key = "build|" ^ file ^ "|" ^ normalize message; file; text; by = [] }

(* A runner's failure line — "✗  <name> (<ms>ms) (<file>:<line>)" (or "FAIL" for ✗) — as a finding
   keyed by its library + test NAME (the test's identity; its timing and line are not). *)
let of_test_line ~lib line =
  let line = String.trim line in
  let after prefix = if String.starts_with ~prefix line then Some (String.trim (String.sub line (String.length prefix) (String.length line - String.length prefix))) else None in
  match (match after "✗ " with Some r -> Some r | None -> after "FAIL ") with
  | None -> None
  | Some rest ->
    (* peel "(file:line)" then "(<ms>ms)" off the end; a name may itself contain parentheses *)
    let peel s =
      if String.ends_with ~suffix:")" s then
        match String.rindex_opt s '(' with
        | Some i when i > 0 && s.[i - 1] = ' ' -> Some (String.trim (String.sub s 0 i), String.sub s (i + 1) (String.length s - i - 2))
        | _ -> None
      else None
    in
    let name, file =
      match peel rest with
      | Some (before, loc) when String.contains loc ':' && not (String.ends_with ~suffix:"ms" loc) -> (
        let file = String.sub loc 0 (String.rindex loc ':') in
        match peel before with Some (n, ms) when String.ends_with ~suffix:"ms" ms -> (n, file) | _ -> (before, file))
      | Some (n, ms) when String.ends_with ~suffix:"ms" ms -> (n, "")
      | _ -> (rest, "")
    in
    Some { key = "test|" ^ lib ^ "|" ^ name; file; text = (if file = "" then "✗ " ^ name else Printf.sprintf "✗ %s (%s)" name file); by = [] }

let to_json (fs : t list) =
  Yojson.Safe.to_string
    (`List
      (List.map
         (fun f ->
           `Assoc [ ("key", `String f.key); ("file", `String f.file); ("text", `String f.text); ("by", `List (List.map (fun s -> `String s) f.by)) ])
         fs))

let of_json (j : Yojson.Safe.t) =
  let str k = function `Assoc kv -> ( match List.assoc_opt k kv with Some (`String s) -> s | _ -> "") | _ -> "" in
  match j with
  | `List items ->
    List.filter_map
      (fun item ->
        let key = str "key" item in
        if key = "" then None
        else
          let by = match item with `Assoc kv -> ( match List.assoc_opt "by" kv with Some (`List l) -> List.filter_map (function `String s -> Some s | _ -> None) l | _ -> []) | _ -> [] in
          Some { key; file = str "file" item; text = str "text" item; by })
      items
  | _ -> []

(* the findings a journal event line carries ([] for a clean verdict or an older event) *)
let of_event_line line =
  match Yojson.Safe.from_string line with
  | `Assoc kv -> ( match List.assoc_opt "findings" kv with Some j -> of_json j | None -> [])
  | _ -> []
  | exception Yojson.Json_error _ -> []

let%test "a diagnostic's key survives its line moving" =
  let a = of_diagnostic ~file:"a.ml" ~message:"Error: expected 2 arguments, got 3 (line 12)" ~text:"a.ml:12" in
  let b = of_diagnostic ~file:"a.ml" ~message:"Error: expected 2 arguments, got 3 (line 40)" ~text:"a.ml:40" in
  a.key = b.key && a.key <> (of_diagnostic ~file:"b.ml" ~message:"Error: expected 2 arguments, got 3" ~text:"").key

let%test "the key is the message's first line (the frame below it is not identity)" =
  (of_diagnostic ~file:"a.ml" ~message:"Error: Unbound value foo\nHint: did you mean fo?" ~text:"").key
  = (of_diagnostic ~file:"a.ml" ~message:"Error: Unbound value foo\nHint: something else" ~text:"").key

let%test "a test failure is keyed by lib + name, not timing or line" =
  match
    ( of_test_line ~lib:"site_components" "✗  empty note renders (600k) (3.2ms) (web/components/note.mlx:6)",
      of_test_line ~lib:"site_components" "FAIL  empty note renders (600k) (41.0ms) (web/components/note.mlx:9)" )
  with
  | Some a, Some b ->
    a.key = b.key && a.key = "test|site_components|empty note renders (600k)" && a.file = "web/components/note.mlx"
  | _ -> false

let%test "a non-failure line is not a finding" = of_test_line ~lib:"x" "  ok  passes (0.1ms) (a.ml:1)" = None

let%test "findings round-trip through an event line" =
  let fs = [ { key = "build|a.ml|E"; file = "a.ml"; text = "a.ml:1\nE"; by = [ "s1"; "s2" ] } ] in
  of_event_line ("{\"id\":3,\"kind\":\"build_failed\",\"findings\":" ^ to_json fs ^ "}") = fs
  && of_event_line "{\"id\":4,\"kind\":\"reload\"}" = []
