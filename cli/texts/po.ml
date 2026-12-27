type entry = { comments : string list; places : string list; fuzzy : bool; context : string option; text : string; many : string option; translated : string list; gone : bool; line : int }
type t = { head : (string * string) list; head_comments : string list; entries : entry list }

let key ?context text = match context with Some context -> context ^ "\004" ^ text | None -> text
let key_of e = key ?context:e.context e.text
let is_translated e = (not e.fuzzy) && e.translated <> [] && List.for_all (( <> ) "") e.translated

exception Wrong of int * string

let after start text = String.sub text (String.length start) (String.length text - String.length start)

(* the text in quotes, which has to be all there is *)
let quoted ~line text =
  let wrong why = raise (Wrong (line, why)) in
  let text = String.trim text in
  let n = String.length text in
  if n < 2 || text.[0] <> '"' || text.[n - 1] <> '"' then wrong "a text stands in quotes";
  let out = Buffer.create n in
  let rec go i =
    if i < n - 1 then
      match text.[i] with
      | '"' -> wrong "a quote inside of a text is written \\\""
      | '\\' when i + 1 < n - 1 ->
        Buffer.add_char out (match text.[i + 1] with 'n' -> '\n' | 't' -> '\t' | 'r' -> '\r' | ('"' | '\\') as c -> c | c -> wrong (Printf.sprintf "\\%c is nothing that a text can have" c));
        go (i + 2)
      | '\\' -> wrong "a text ends in quotes"
      | c -> Buffer.add_char out c; go (i + 1)
  in
  go 1;
  Buffer.contents out

type field = Context | Text | Many | Form of int

let nothing line = { comments = []; places = []; fuzzy = false; context = None; text = ""; many = None; translated = []; gone = false; line }

let head_of text =
  List.filter_map
    (fun line -> match String.index_opt line ':' with Some i -> Some (String.sub line 0 i, String.trim (after (String.sub line 0 (i + 1)) line)) | None -> None)
    (String.split_on_char '\n' text)

let parse text =
  let entries = ref [] and now = ref (nothing 1) and field = ref None and has_text = ref false in
  let finish () =
    if !has_text then begin
      if !now.translated = [] then raise (Wrong (!now.line, "there is a msgid without a msgstr"));
      entries := { !now with comments = List.rev !now.comments; places = List.rev !now.places; translated = List.rev !now.translated } :: !entries
    end;
    has_text := false;
    field := None
  in
  let say ~line name text =
    let begins = match name with Context -> true | Text -> !field <> Some Context | Many | Form _ -> false in
    if begins && !has_text then (finish (); now := nothing line);
    (match name with
    | Context -> now := { !now with context = Some text; line }
    | Text -> has_text := true; now := { !now with text; line = (if !now.context = None then line else !now.line) }
    | Many -> if not !has_text then raise (Wrong (line, "msgid_plural stands behind its msgid")); now := { !now with many = Some text }
    | Form n ->
      if not !has_text then raise (Wrong (line, "msgstr stands behind its msgid"));
      if n <> List.length !now.translated then raise (Wrong (line, Printf.sprintf "here belongs msgstr[%d]" (List.length !now.translated)));
      now := { !now with translated = text :: !now.translated });
    field := Some name
  in
  let more ~line text =
    match !field with
    | None -> raise (Wrong (line, "this text belongs to nothing"))
    | Some Context -> now := { !now with context = Option.map (fun was -> was ^ text) !now.context }
    | Some Text -> now := { !now with text = !now.text ^ text }
    | Some Many -> now := { !now with many = Option.map (fun was -> was ^ text) !now.many }
    | Some (Form _) -> now := { !now with translated = (match !now.translated with last :: rest -> (last ^ text) :: rest | [] -> []) }
  in
  let words = [ ("msgctxt ", Context); ("msgid_plural ", Many); ("msgid ", Text); ("msgstr ", Form 0) ] in
  let rec statement ~line text =
    let text = String.trim text in
    match List.find_opt (fun (word, _) -> String.starts_with ~prefix:word text) words with
    | Some (word, name) -> say ~line name (quoted ~line (after word text))
    | None when String.starts_with ~prefix:"\"" text -> more ~line (quoted ~line text)
    | None when String.starts_with ~prefix:"msgstr[" text -> (
      match String.index_opt text ']' with
      | Some close when int_of_string_opt (String.sub text 7 (close - 7)) <> None -> say ~line (Form (int_of_string (String.sub text 7 (close - 7)))) (quoted ~line (after (String.sub text 0 (close + 1)) text))
      | _ -> raise (Wrong (line, "a form is written msgstr[0]")))
    | None -> raise (Wrong (line, "a line here is msgid, msgstr, msgctxt or msgid_plural with a text in quotes, or it begins with #"))
  and read line text =
    let text = String.trim text in
    let comment change = if !has_text then (finish (); now := nothing line); now := change !now in
    if text = "" then (finish (); now := nothing (line + 1))
    else if String.starts_with ~prefix:"#~|" text then ()
    else if String.starts_with ~prefix:"#~" text then (statement ~line (after "#~" text); now := { !now with gone = true })
    else if String.starts_with ~prefix:"#:" text then
      comment (fun e -> { e with places = List.rev_append (List.filter (( <> ) "") (String.split_on_char ' ' (after "#:" text))) e.places })
    else if String.starts_with ~prefix:"#," text then
      comment (fun e ->
          let flags = List.map String.trim (String.split_on_char ',' (after "#," text)) in
          let others = List.filter (fun flag -> flag <> "fuzzy" && flag <> "") flags in
          { e with fuzzy = List.mem "fuzzy" flags; comments = (if others = [] then e.comments else ("#, " ^ String.concat ", " others) :: e.comments) })
    else if text.[0] = '#' then comment (fun e -> { e with comments = text :: e.comments })
    else statement ~line text
  in
  match
    List.iteri (fun i line -> read (i + 1) line) (String.split_on_char '\n' (if String.starts_with ~prefix:"\xEF\xBB\xBF" text then after "\xEF\xBB\xBF" text else text));
    finish ()
  with
  | exception Wrong (line, why) -> Error (line, why)
  | () -> (
    let entries = List.rev !entries in
    let head, entries = List.partition (fun e -> e.text = "" && e.context = None) entries in
    let seen = Hashtbl.create 64 in
    let again = List.find_opt (fun e -> (not e.gone) && (Hashtbl.mem seen (key_of e) || (Hashtbl.add seen (key_of e) (); false))) entries in
    match again with
    | Some e -> Error (e.line, Printf.sprintf "%S is translated twice" e.text)
    | None -> (
      match head with
      | [] -> Ok { head = []; head_comments = []; entries }
      | h :: _ -> Ok { head = head_of (String.concat "" h.translated); head_comments = h.comments; entries }))

let escaped text =
  let out = Buffer.create (String.length text + 2) in
  String.iter (function '"' -> Buffer.add_string out "\\\"" | '\\' -> Buffer.add_string out "\\\\" | '\n' -> Buffer.add_string out "\\n" | '\t' -> Buffer.add_string out "\\t" | '\r' -> Buffer.add_string out "\\r" | c -> Buffer.add_char out c) text;
  "\"" ^ Buffer.contents out ^ "\""

(* a text of several lines stands in as many, as the other programs write it *)
let field name text =
  match String.split_on_char '\n' text with
  | [ _ ] -> [ name ^ " " ^ escaped text ]
  | [ line; "" ] -> [ name ^ " " ^ escaped (line ^ "\n") ]
  | lines ->
    let n = List.length lines in
    (name ^ " \"\"") :: List.filter_map (fun (i, line) -> if i = n - 1 then if line = "" then None else Some (escaped line) else Some (escaped (line ^ "\n"))) (List.mapi (fun i line -> (i, line)) lines)

let entry e =
  let statements =
    Option.fold ~none:[] ~some:(field "msgctxt") e.context @ field "msgid" e.text
    @ match e.many with
      | None -> field "msgstr" (String.concat "" e.translated)
      | Some many -> field "msgid_plural" many @ List.concat (List.mapi (fun i text -> field (Printf.sprintf "msgstr[%d]" i) text) e.translated)
  in
  e.comments @ List.map (( ^ ) "#: ") e.places @ (if e.fuzzy then [ "#, fuzzy" ] else []) @ if e.gone then List.map (( ^ ) "#~ ") statements else statements

let print t =
  let head = t.head_comments @ field "msgid" "" @ field "msgstr" (String.concat "" (List.map (fun (name, value) -> name ^ ": " ^ value ^ "\n") t.head)) in
  (* the head is always written over several lines *)
  let head = List.concat_map (fun line -> if String.starts_with ~prefix:"msgstr \"" line && line <> "msgstr \"\"" then [ "msgstr \"\""; after "msgstr " line ] else [ line ]) head in
  String.concat "\n\n" (List.map (String.concat "\n") (head :: List.map entry t.entries)) ^ "\n"

let%fixture file = {|# German
msgid ""
msgstr ""
"Language: de\n"
"Plural-Forms: nplurals=2; plural=(n != 1);\n"

# a word to the translator
#: web/a.mlx:3
#: lib/b.ml:9
msgctxt "status"
msgid "Open"
msgstr "Offen"

#, fuzzy
msgid "{n} item"
msgid_plural "{n} items"
msgstr[0] "{n} \"Ding\""
msgstr[1] "{n} Dinge"

msgid ""
"one\n"
"two"
msgstr ""
"eins\n"
"zwei"

#~ msgid "Gone"
#~ msgstr "Weg"
|}

let%test "a file comes back as it was, and says what is in it" =
  let t = Result.get_ok (parse file) in
  print t = file
  && List.assoc_opt "Plural-Forms" t.head = Some "nplurals=2; plural=(n != 1);"
  && List.map (fun e -> (key_of e, is_translated e, e.gone, e.line)) t.entries
     = [ ("status\004Open", true, false, 10); ("{n} item", false, false, 15); ("one\ntwo", true, false, 20); ("Gone", true, true, 27) ]

let%test "what other programs write is read: no empty line between, a text in pieces, a mark at the beginning, lines of Windows" =
  let t = Result.get_ok (parse "\xEF\xBB\xBFmsgid \"a\"\r\nmsgstr \"\"\r\n\"b\"\r\n\"c\"\r\n#: x.ml:1 y.ml:2\r\nmsgid \"d\"\r\nmsgstr \"e\"\r\nmsgid \"f\"\r\nmsgstr \"\"") in
  List.map (fun e -> (e.text, e.translated, e.places)) t.entries = [ ("a", [ "bc" ], []); ("d", [ "e" ], [ "x.ml:1"; "y.ml:2" ]); ("f", [ "" ], []) ]

let%test "a mistake is told with its line" =
  let line text = match parse text with Error (line, _) -> line | Ok _ -> 0 in
  List.map line [ "msgid \"a\"\nmsgstr \"b"; "msgid \"a\"\n\nmsgid \"b\"\nmsgstr \"\""; "hello"; "msgid \"a\"\nmsgstr[1] \"b\""; "msgid \"a\"\nmsgstr \"\"\n\nmsgid \"a\"\nmsgstr \"\""; "msgstr \"a\"" ] = [ 2; 1; 1; 2; 4; 1 ]

let%prop "whatever is written is read" =
  Hunt_prop.agree ~count:200 Hunt_prop.Gen.(pair string string) (fun (text, translated) -> Some ("a" ^ text, translated)) (fun (text, translated) ->
      let entry = { (nothing 1) with text = "a" ^ text; translated = [ translated ] } in
      match parse (print { head = []; head_comments = []; entries = [ entry ] }) with Ok { entries = [ e ]; _ } -> Some (e.text, String.concat "" e.translated) | _ -> None)
