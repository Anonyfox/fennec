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

(* Where [sep] begins in [s]: at [from] or later, and at its end no further than [until]. *)
let find s sep ~from ~until =
  let m = String.length sep in
  let rec is_there i k = k = m || (String.unsafe_get s (i + k) = String.unsafe_get sep k && is_there i (k + 1)) in
  let rec go from =
    match String.index_from_opt s from sep.[0] with
    | Some i when i + m <= until -> if is_there i 1 then Some i else go (i + 1)
    | _ -> None
  in
  go from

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
let meant value =
  let with_sign s (written, sign) =
    let until = String.length s in
    let rec pieces from found =
      match find s written ~from ~until with
      | Some i -> pieces (i + String.length written) (String.sub s from (i - from) :: found)
      | None -> List.rev (String.sub s from (until - from) :: found)
    in
    String.concat sign (pieces 0 [])
  in
  List.fold_left with_sign value [ ({|\"|}, {|"|}); ("%22", {|"|}); ("%0D", "\r"); ("%0A", "\n") ]

(* what such a line says, as its [name] *)
let said v key =
  List.find_map
    (fun part ->
      match String.index_opt part '=' with
      | Some i when String.lowercase_ascii (String.trim (String.sub part 0 i)) = key ->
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

let is_form content_type = String.starts_with ~prefix:"multipart/form-data" (String.lowercase_ascii content_type)

(* It has a limit (RFC 2046 §5.1.1), and it is looked for in all that was sent. One with the end of a line in it would be found nowhere. *)
let is_boundary text = text <> "" && String.length text <= 70 && String.for_all (fun c -> c >= ' ' && c <> '\127') text

let boundary_of_content_type content_type = match said content_type "boundary" with Some text when is_boundary text -> Some text | _ -> None

let%test_unit "what is a boundary" =
  let is what expected = Hunt_unit.check_eq what ~show:(Option.value ~default:"none") ~expected ~got:(boundary_of_content_type ("multipart/form-data" ^ what)) in
  is "; boundary=X" (Some "X");
  is {|; charset=utf-8; Boundary="a; b"|} (Some "a; b");
  is "; boundary=*****" (Some "*****");
  is ("; boundary=" ^ String.make 70 '-') (Some (String.make 70 '-'));
  is ("; boundary=" ^ String.make 71 '-') None;
  is "; boundary=a\rb" None;
  is "; boundary=" None;
  is "" None

(* What stands between two of the lines with the boundary: a part has lines that say what it is, an empty one, and its text. One
   without an empty line has no text. *)
let part body ~from ~until =
  let ends, begins = match find body "\r\n\r\n" ~from ~until with Some i -> (i, i + 4) | None -> (until, until) in
  let headers =
    List.filter_map
      (fun line -> Option.map (fun i -> (String.trim (String.sub line 0 i), String.trim (String.sub line (i + 1) (String.length line - i - 1)))) (String.index_opt line ':'))
      (String.split_on_char '\n' (String.sub body from (ends - from)))
  in
  let said key = Option.bind (Headers.get headers "content-disposition") (fun line -> said line key) in
  Option.map
    (fun name ->
      { name; filename = Option.map own_name (said "filename"); content_type = Option.value (Headers.get headers "content-type") ~default:"text/plain";
        data = String.sub body begins (until - begins) })
    (said "name")

(* The boundary counts where a line begins with it, and the end of the line before belongs to it. So what is looked for begins with a sign
   that it has only once: letters that nearly are it are looked at twice at the most. *)
let parse ~boundary body =
  let line = "\r\n--" ^ boundary and n = String.length body in
  let m = String.length line in
  let rec parts from found =
    if from + 2 <= n && body.[from] = '-' && body.[from + 1] = '-' then found (* the last one *)
    else
      match find body line ~from ~until:n with
      | Some until -> parts (until + m) (part body ~from ~until :: found)
      | None -> part body ~from ~until:n :: found
  in
  let found =
    if not (is_boundary boundary) then []
    else if String.starts_with ~prefix:("--" ^ boundary) body then parts (m - 2) []
    else match find body line ~from:0 ~until:n with Some i -> parts (i + m) [] | None -> []
  in
  List.filter_map Fun.id (List.rev found)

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

let%test_unit "the boundary counts where a line begins with it, until the last one" =
  let field name text = Printf.sprintf "--X\r\nContent-Disposition: form-data; name=%s\r\n\r\n%s\r\n" name text in
  let got body = List.map (fun p -> (p.name, p.data)) (parse ~boundary:"X" body) in
  let is what body expected = Hunt_unit.check what (got body = expected) in
  is "in the middle of a line" (field "a" "one --X two\n--X" ^ "--X--") [ ("a", "one --X two\n--X") ];
  is "before the first" ("not a part\r\n" ^ field "a" "1" ^ "--X--") [ ("a", "1") ];
  is "behind the last" (field "a" "1" ^ "--X--\r\n" ^ field "b" "2") [ ("a", "1") ];
  is "no last one" (field "a" "1" ^ field "b" "2") [ ("a", "1"); ("b", "2\r\n") ];
  is "empty" (field "a" "" ^ "--X\r\nContent-Disposition: form-data; name=b\r\n\r\n--X--") [ ("a", ""); ("b", "") ]

(* Whoever sends it chooses the boundary and the text. The time of a test is limited, and these would take many times as long if the
   search began anew behind each letter, or ran on to the end for each part. *)
let%test_unit "a body that nearly is the boundary everywhere costs what it is long [budget 250ms: six million letters]" =
  let boundary = String.make 70 '-' and size = 2_000_000 in
  let full text = String.concat "" (List.init (size / String.length text) (fun _ -> text)) in
  let nothing what body = Hunt_unit.check what (parse ~boundary body = []) in
  nothing "nothing but hyphens" (String.make size '-');
  nothing "lines that lack one" (full ("\r\n" ^ String.make 71 '-' ^ "x"));
  nothing "parts with nothing in them" (full ("\r\n--" ^ boundary))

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
