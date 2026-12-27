(* See mistake.mli. *)

(* dune tells a rule's command the build folder it runs in *)
let authored file =
  match Sys.getenv_opt "INSIDE_DUNE" with
  | None | Some "1" -> file
  | Some context -> (
    match (Unix.realpath context ^ "/", Unix.realpath file) with
    | exception Unix.Unix_error _ -> file
    | context, full when String.starts_with ~prefix:context full ->
      let n = String.length context in
      String.sub full n (String.length full - n)
    | _ -> file)

let frame text file line from until =
  let lines () = match text with Some text -> String.split_on_char '\n' text | None -> In_channel.with_open_bin file In_channel.input_lines in
  match List.nth_opt (lines ()) (line - 1) with
  | None | (exception Sys_error _) -> ""
  | Some text ->
    let gutter = Printf.sprintf "%d | " line in
    Printf.sprintf "\n%s%s\n%s%s" gutter text (String.make (String.length gutter + from) ' ') (String.make (max 1 (until - from)) '^')

let has_place = String.starts_with ~prefix:"File \""

let explain ?(file = "") ?source text =
  let placed line =
    match Scanf.sscanf_opt line "File %S, line %d, characters %d-%d:%!" (fun named line from until -> (named, line, from, until)) with
    | None -> line
    | Some (named, line, from, until) ->
      let file = if named = "" then file else named in
      Printf.sprintf "File \"%s\", line %d, characters %d-%d:%s" (authored file) line from until (frame source file line from until)
  in
  String.concat "\n" (List.map placed (String.split_on_char '\n' text))

let%test "the file as it was written, its line, a mark; the rest as it is" =
  let context = Unix.realpath (Filename.temp_dir "context" "") in
  let sheet = Filename.concat context "main.css" in
  Out_channel.with_open_bin sheet (fun oc -> output_string oc ".a {}\n.b { c: ; }\n");
  let inside = Sys.getenv_opt "INSIDE_DUNE" in
  Unix.putenv "INSIDE_DUNE" context;
  let said = explain (Printf.sprintf "File \"%s\", line 2, characters 8-9:\nError: no" sheet) in
  let unnamed = explain ~file:sheet "File \"\", line 1, characters 0-2:" in
  Unix.putenv "INSIDE_DUNE" (Option.value inside ~default:"1");
  Sys.remove sheet;
  Unix.rmdir context;
  said = "File \"main.css\", line 2, characters 8-9:\n2 | .b { c: ; }\n            ^\nError: no"
  && unnamed = "File \"main.css\", line 1, characters 0-2:\n1 | .a {}\n    ^^"

let%test "a line of a file that somebody has in memory" =
  explain ~file:"a.css" ~source:".a {}\n.b { c: ; }" "File \"\", line 2, characters 8-9:" = "File \"a.css\", line 2, characters 8-9:\n2 | .b { c: ; }\n            ^"

let%test "a text without a place, a file that is not there" =
  explain "input not found: x" = "input not found: x"
  && explain "File \"nowhere.css\", line 1, characters 0-1:\nError: no" = "File \"nowhere.css\", line 1, characters 0-1:\nError: no"
