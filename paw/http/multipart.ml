(* multipart/form-data parsing (RFC 7578) — pure. A request body of this type is a
   sequence of parts separated by a boundary; each part has its own headers
   (Content-Disposition gives the field [name] and, for files, a [filename]) and a
   raw payload. Used for HTML form submissions that include file uploads. *)

type part = {
  name : string;             (* the form field name *)
  filename : string option;  (* present for file parts *)
  content_type : string;     (* the part's Content-Type (default text/plain) *)
  data : string;             (* the raw payload bytes *)
}

(* find [sep] in [s] at or after [from]; index or -1 *)
let find_from (s : string) (sep : string) (from : int) : int =
  let n = String.length s and m = String.length sep in
  if m = 0 then from
  else begin
    let rec go i = if i + m > n then -1 else if String.sub s i m = sep then i else go (i + 1) in
    go from
  end

(* split [s] on every occurrence of [sep] *)
let split_on (s : string) (sep : string) : string list =
  let m = String.length sep in
  let rec go start acc =
    match find_from s sep start with
    | -1 -> List.rev (String.sub s start (String.length s - start) :: acc)
    | i -> go (i + m) (String.sub s start (i - start) :: acc)
  in
  if m = 0 then [ s ] else go 0 []

let strip_leading_crlf s =
  if String.length s >= 2 && s.[0] = '\r' && s.[1] = '\n' then String.sub s 2 (String.length s - 2) else s

let strip_trailing_crlf s =
  let n = String.length s in
  if n >= 2 && s.[n - 2] = '\r' && s.[n - 1] = '\n' then String.sub s 0 (n - 2) else s

(* the boundary token from a multipart Content-Type, e.g. "...; boundary=abc" *)
let boundary_of_content_type (ct : string) : string option =
  let parts = String.split_on_char ';' ct in
  List.find_map
    (fun p ->
      let p = String.trim p in
      match String.index_opt p '=' with
      | Some i when String.trim (String.sub p 0 i) = "boundary" ->
        let v = String.trim (String.sub p (i + 1) (String.length p - i - 1)) in
        let v = if String.length v >= 2 && v.[0] = '"' && v.[String.length v - 1] = '"'
                then String.sub v 1 (String.length v - 2) else v in
        if v = "" then None else Some v
      | _ -> None)
    parts

(* ──── boundary_of_content_type ──── *)
let%test "boundary extracts"    = boundary_of_content_type "multipart/form-data; boundary=X" = Some "X"
let%test "boundary quoted"      = boundary_of_content_type {|multipart/form-data; boundary="a b"|} = Some "a b"
let%test "boundary absent"      = boundary_of_content_type "text/plain" = None

(* the parts between semicolons; one in quotes belongs to its value *)
let parts v =
  let b = Buffer.create 32 and quoted = ref false and before = ref [] in
  let ends () = before := Buffer.contents b :: !before; Buffer.clear b in
  String.iteri
    (fun i c ->
      if c = '"' && not (i > 0 && v.[i - 1] = '\\') then quoted := not !quoted;
      if c = ';' && not !quoted then ends () else Buffer.add_char b c)
    v;
  ends ();
  List.rev !before

(* A browser writes a quote and the ends of a line in a name so, and nothing else; curl has a backslash before a quote. *)
let meant value = List.fold_left (fun s (written, sign) -> String.concat sign (split_on s written)) value [ ({|\"|}, {|"|}); ("%22", {|"|}); ("%0D", "\r"); ("%0A", "\n") ]

(* what a Content-Disposition says, as its [name] *)
let said v key =
  List.find_map
    (fun part ->
      match String.index_opt part '=' with
      | Some i when String.trim (String.sub part 0 i) = key ->
        let value = String.trim (String.sub part (i + 1) (String.length part - i - 1)) in
        let n = String.length value in
        Some (meant (if n >= 2 && value.[0] = '"' && value.[n - 1] = '"' then String.sub value 1 (n - 2) else value))
      | _ -> None)
    (parts v)

(* A client can say any name, also one with steps up, and some once sent the whole path on their own disk. *)
let own_name name =
  let last by s = List.hd (List.rev (String.split_on_char by s)) in
  match String.of_seq (Seq.filter (fun c -> c >= ' ' && c <> '\127') (String.to_seq (last '/' (last '\\' name)))) with
  | "." | ".." -> ""
  | name -> name

let parse_part (chunk : string) : part option =
  let chunk = strip_leading_crlf chunk in
  match find_from chunk "\r\n\r\n" 0 with
  | -1 -> None
  | i ->
    let raw_headers = String.sub chunk 0 i in
    let data = strip_trailing_crlf (String.sub chunk (i + 4) (String.length chunk - i - 4)) in
    let headers =
      String.split_on_char '\n' raw_headers
      |> List.filter_map (fun line ->
             let line = (if line <> "" && line.[String.length line - 1] = '\r'
                         then String.sub line 0 (String.length line - 1) else line) in
             match String.index_opt line ':' with
             | Some j ->
               Some (String.trim (String.sub line 0 j),
                     String.trim (String.sub line (j + 1) (String.length line - j - 1)))
             | None -> None)
    in
    let said = Option.fold ~none:(fun _ -> None) ~some:said (Headers.get headers "content-disposition") in
    (match said "name" with
     | Some name ->
       Some { name; filename = Option.map own_name (said "filename");
              content_type = Option.value (Headers.get headers "content-type") ~default:"text/plain";
              data }
     | None -> None)

(* parse a multipart/form-data [body] given its [boundary] *)
let parse ~(boundary : string) (body : string) : part list =
  split_on body ("--" ^ boundary)
  |> List.filter_map (fun chunk ->
         (* skip the preamble ("") and the closing delimiter (starts with "--") *)
         if chunk = "" || (String.length chunk >= 2 && chunk.[0] = '-' && chunk.[1] = '-') then None
         else parse_part chunk)

(* ──── parse ──── *)
let _test_body =
  String.concat ""
    [ "--X\r\n";
      "Content-Disposition: form-data; name=\"title\"\r\n\r\n";
      "Hello World\r\n";
      "--X\r\n";
      "Content-Disposition: form-data; name=\"upload\"; filename=\"a.txt\"\r\n";
      "Content-Type: text/plain\r\n\r\n";
      "file\r\ncontents\r\n";
      "--X--\r\n" ]

let%test "parse two parts"      = List.length (parse ~boundary:"X" _test_body) = 2

let%test_unit "parse field part" =
  match parse ~boundary:"X" _test_body with
  | field :: _ ->
    Hunt_unit.check "field name"        (field.name = "title");
    Hunt_unit.check "field no filename"  (field.filename = None);
    Hunt_unit.check "field data"         (field.data = "Hello World")
  | _ -> Hunt_unit.check "expected parts" false

let%test_unit "parse file part" =
  match parse ~boundary:"X" _test_body with
  | _ :: file :: _ ->
    Hunt_unit.check "file name"         (file.name = "upload");
    Hunt_unit.check "file filename"      (file.filename = Some "a.txt");
    Hunt_unit.check "file content-type"  (file.content_type = "text/plain");
    Hunt_unit.check "file data"          (file.data = "file\r\ncontents")
  | _ -> Hunt_unit.check "expected two parts" false

let%test "parse empty body"     = parse ~boundary:"X" "" = []

let%test_unit "a file has its own name, whatever is in it and whatever the client makes of it" =
  let sent filename =
    match parse ~boundary:"X" (Printf.sprintf "--X\r\nContent-Disposition: form-data; name=\"cv; mine\"; filename=%s\r\n\r\ndata\r\n--X--\r\n" filename) with
    | [ { name = "cv; mine"; filename; data = "data"; _ } ] -> filename
    | _ -> Some "no such part"
  in
  let is what filename expected = Hunt_unit.check_eq what ~show:(Option.value ~default:"none") ~expected:(Some expected) ~got:(sent filename) in
  is "a semicolon" {|"report; final=1.pdf"|} "report; final=1.pdf";
  is "a quote of a browser's" {|"say %22hi%22 100%25.txt"|} {|say "hi" 100%25.txt|};
  is "a quote of curl's" {|"say \"hi\".txt"|} {|say "hi".txt|};
  is "without quotes" "notes.txt" "notes.txt";
  is "none was chosen" {|""|} "";
  is "steps" {|"../../etc/cron.d/x"|} "x";
  is "nothing but a step" {|"a/.."|} "";
  is "a whole path" {|"C:\Users\fox\cv.pdf"|} "cv.pdf";
  is "signs that nobody sees" "\"a\000b\127.txt%0D%0Ax\"" "ab.txtx"

(* robustness: a multipart body is attacker-controlled — parsing must never raise, for ANY
   boundary and ANY body (it always splits on "--"^boundary, so it also always terminates). *)
let%prop "parse never raises on arbitrary input" = fun (boundary : string) (body : string) ->
  ignore (parse ~boundary body); true

(* ──── individual field / file assertions ──── *)

(* promote sub-checks to standalone tests for fine-grained failure reporting *)
let%test "field name is title"       = (match parse ~boundary:"X" _test_body with f :: _ -> f.name = "title" | _ -> false)
let%test "field has no filename"     = (match parse ~boundary:"X" _test_body with f :: _ -> f.filename = None | _ -> false)
let%test "field default content-type" = (match parse ~boundary:"X" _test_body with f :: _ -> f.content_type = "text/plain" | _ -> false)
let%test "file filename is a.txt"    = (match parse ~boundary:"X" _test_body with _ :: f :: _ -> f.filename = Some "a.txt" | _ -> false)
let%test "file data preserves CRLF"  = (match parse ~boundary:"X" _test_body with _ :: f :: _ -> f.data = "file\r\ncontents" | _ -> false)
