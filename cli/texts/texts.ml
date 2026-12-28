type file = { lang : string; path : string; plural : Plural.t; po : Po.t }
type t = { written_in : string; files : file list }

let ( let* ) = Result.bind
let langs t = t.written_in :: List.filter (( <> ) t.written_in) (List.map (fun file -> file.lang) t.files)
let source_language = "X-Source-Language"

(* a language as a browser says it: de, pt-BR *)
let is_a_language name =
  match String.split_on_char '-' name with
  | first :: rest -> let ok n part = String.length part >= 2 && String.length part <= n && String.for_all (function 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' -> true | _ -> false) part in ok 3 first && List.for_all (ok 8) rest
  | [] -> false

let check_entry ~plural (e : Po.entry) =
  let wants part = List.sort_uniq compare (part e.text @ Option.fold ~none:[] ~some:part e.many) in
  let holes = wants Fennec_texts.holes and marks = wants Fennec_texts.marks in
  let show = List.map (Printf.sprintf "{%s}") and tags = List.map (Printf.sprintf "<%s>") in
  let lacks wanted there = List.filter (fun one -> not (List.mem one there)) wanted in
  let of_text text =
    let has = Fennec_texts.holes text and has_marks = Fennec_texts.marks text in
    match (show (lacks has holes) @ tags (lacks has_marks marks), (if e.many = None then show (lacks holes has) else []) @ tags (lacks marks has_marks)) with
    | [], [] -> None
    | [], lost -> Some (Printf.sprintf "%S has no %s, which its text has" text (String.concat " and no " lost))
    | strange, _ -> Some (Printf.sprintf "%S has %s, and its text has not" text (String.concat " and " strange))
  in
  if not (Po.is_translated e) || e.gone then None
  else if e.many <> None && List.length e.translated <> Plural.forms plural then
    Some (Printf.sprintf "%S has %d forms here, and Plural-Forms says %d" e.text (List.length e.translated) (Plural.forms plural))
  else List.find_map of_text e.translated

module Addresses = Fennec_texts.Addresses

let is_address (e : Po.entry) = e.context = Some Addresses.context

(* A part of an address has one meaning wherever it can stand, in both directions *)
let check_addresses entries =
  let of_ (e : Po.entry) =
    match String.index_opt e.text '/' with
    | Some i -> (e, Some (String.sub e.text 0 i), String.sub e.text (i + 1) (String.length e.text - i - 1), List.hd e.translated)
    | None -> (e, None, e.text, List.hd e.translated)
  in
  let all = List.map of_ (List.filter (fun (e : Po.entry) -> is_address e && Po.is_translated e && not e.gone) entries) in
  let by_name = Hashtbl.create 64 and by_address = Hashtbl.create 64 in
  List.iter (fun ((_, _, name, said) as one) -> Hashtbl.add by_name name one; Hashtbl.add by_address said one) all;
  let wrong ((e : Po.entry), before, name, said) =
    let at_the_same_place (_, other, _, _) = other = None || before = None || other = before in
    let there table key is = List.find_opt (fun one -> is one && at_the_same_place one) (Hashtbl.find_all table key) in
    if name = "" || before = Some "" || String.contains name '/' then Some (Printf.sprintf "%S is the name of one part of an address, or of two: \"planets/moon\" is the moon behind planets" e.text)
    else if String.contains said '/' || List.mem said [ "."; ".." ] then Some (Printf.sprintf "%S is to be one part of an address, so it has no slash" said)
    else
      match (there by_address said (fun (_, _, other, _) -> other <> name), there by_name said (fun (_, _, _, other) -> other <> said)) with
      | Some (_, _, other, _), _ -> Some (Printf.sprintf "%S would be the address of %S and of %S. With the part before it an entry is for one place: \"planets/%s\"" said name other name)
      | None, Some _ -> Some (Printf.sprintf "%S cannot be the address of %S: it is the name of another page, which has one of its own here" said name)
      | None, None -> None
  in
  List.find_map (fun ((e : Po.entry), _, _, _ as one) -> Option.map (fun why -> (e.line, why)) (wrong one)) all

let read_file path =
  let lang = Filename.chop_suffix (Filename.basename path) ".po" in
  let told line why = Error (Printf.sprintf "File \"%s\", line %d:\nError: %s" path line why) in
  if not (is_a_language lang) then told 1 "a file of texts/ is called like its language: de.po, pt-BR.po"
  else
    match Po.parse (In_channel.with_open_bin path In_channel.input_all) with
    | Error (line, why) -> told line why
    | Ok po -> (
      match Option.fold ~none:(Ok Plural.one_or_many) ~some:Plural.parse (List.assoc_opt "Plural-Forms" po.head) with
      | Error why -> told 1 why
      | Ok plural -> (
        match List.find_map (fun (e : Po.entry) -> Option.map (fun why -> (e.line, why)) (check_entry ~plural e)) po.entries with
        | Some (line, why) -> told line why
        | None -> ( match check_addresses po.entries with Some (line, why) -> told line why | None -> Ok { lang; path; plural; po })))

let read folder =
  let names = match Sys.readdir folder with names -> List.sort compare (Array.to_list names) | exception Sys_error _ -> [] in
  let names = List.filter (fun name -> Filename.check_suffix name ".po" && name.[0] <> '.') names in
  let* files = List.fold_right (fun name rest -> let* rest = rest in let* file = read_file (Filename.concat folder name) in Ok (file :: rest)) names (Ok []) in
  let said = List.filter_map (fun file -> Option.map (fun lang -> (lang, file)) (List.assoc_opt source_language file.po.head)) files in
  let written_in = match said with (lang, _) :: _ -> lang | [] -> "en" in
  match (List.find_opt (fun (lang, _) -> lang <> written_in) said, List.find_opt (fun file -> file.lang = written_in) files) with
  | Some (lang, file), _ -> Error (Printf.sprintf "File \"%s\", line 1:\nError: the code is written in one language: %s says %s here, and another file %s" file.path source_language lang written_in)
  | None, Some file when written_in = "en" ->
    Error (Printf.sprintf "File \"%s\", line 1:\nError: the code itself is in en, so nothing is translated into it. If it is written in another language, each file says so in its head: \"%s: de\\n\"" file.path source_language)
  | None, _ -> Ok { written_in; files }

let known file =
  let known = Hashtbl.create 256 in
  List.iter (fun (e : Po.entry) -> Hashtbl.replace known (Po.key_of e) e) file.po.entries;
  known

let once said =
  let seen = Hashtbl.create 256 in
  List.filter (fun one -> let key = Said.key one in (not (Hashtbl.mem seen key)) && (Hashtbl.add seen key (); true)) said

let has_its_forms (said : Said.t) (e : Po.entry) = Po.is_translated e && (not e.gone) && (said.many = None || e.many <> None)
(* The file of the language that the code is written in has only what Fennec says, which is English *)
let for_ file said = if List.assoc_opt source_language file.po.head = Some file.lang then List.filter Own.is_own said else said
let missing file said = let said = for_ file said and known = known file in List.filter (fun one -> match Hashtbl.find_opt known (Said.key one) with Some e -> not (has_its_forms one e) | None -> true) (once said)

let near text other = let limit = max 1 (String.length text / 5) in String.edit_distance ~limit:(limit + 1) text other <= limit

let merged ?(names = []) file said =
  let said = for_ file said in
  let known = known file and used = Hashtbl.create 256 and places = Hashtbl.create 256 in
  List.iter (fun one -> let key = Said.key one in Hashtbl.replace places key ((if Own.is_own one then one.Said.file else one.file ^ ":" ^ string_of_int one.line) :: Option.value (Hashtbl.find_opt places key) ~default:[])) said;
  let said = once said in
  List.iter (fun one -> Hashtbl.replace used (Said.key one) ()) said;
  let left = List.filter (fun (e : Po.entry) -> not (Hashtbl.mem used (Po.key_of e)) && not (is_address e)) file.po.entries in
  let empty (one : Said.t) = List.init (if one.many = None then 1 else Plural.forms file.plural) (fun _ -> "") in
  let entry (one : Said.t) : Po.entry =
    let places = List.rev (Hashtbl.find places (Said.key one)) in
    let made : Po.entry = { comments = []; places; fuzzy = false; context = one.context; text = one.text; many = one.many; translated = empty one; gone = false; line = 0 } in
    match Hashtbl.find_opt known (Said.key one) with
    | Some e when List.length e.translated = List.length made.translated -> { e with places; many = one.many; gone = false }
    (* it has become one of several, or none of them any more: what there is helps *)
    | Some e -> { made with comments = e.comments; translated = List.map (fun _ -> List.hd e.translated) made.translated; fuzzy = List.hd e.translated <> "" }
    | None -> (
      match List.find_opt (fun (e : Po.entry) -> (not e.gone) && Po.is_translated e && e.context = one.context && List.length e.translated = List.length made.translated && near one.text e.text) left with
      | Some e -> { made with comments = e.comments; translated = e.translated; fuzzy = true }
      | None -> (
        match if Own.is_own one then Own.translated ~lang:file.lang one.text else None with Some known -> { made with translated = [ known ] } | None -> made))
  in
  let entries = List.map entry said in
  let gone = List.filter_map (fun (e : Po.entry) -> if Po.is_translated e || e.gone then Some { e with gone = true; places = [] } else None) left in
  let addresses = List.filter is_address file.po.entries in
  let has name = List.exists (fun (e : Po.entry) -> e.text = name || String.ends_with ~suffix:("/" ^ name) e.text) addresses in
  let of_a_page name : Po.entry = { comments = []; places = []; fuzzy = false; context = Some Addresses.context; text = name; many = None; translated = [ "" ]; gone = false; line = 0 } in
  let names = if List.assoc_opt source_language file.po.head = Some file.lang then [] else List.filter (fun name -> not (has name)) names in
  { file with po = { file.po with entries = addresses @ List.map of_a_page names @ entries @ gone } }

let line_of file said =
  match Po.parse (Po.print file.po) with
  | Ok po -> ( match List.find_opt (fun e -> Po.key_of e = Said.key said) po.entries with Some e -> e.line | None -> 1)
  | Error (line, _) -> line

(* as gettext and the Unicode tables have them *)
let plural_of lang =
  let slavic = "nplurals=3; plural=(n%10==1 && n%100!=11 ? 0 : n%10>=2 && n%10<=4 && (n%100<10 || n%100>=20) ? 1 : 2);" in
  match lang with
  | "pt-BR" -> "nplurals=2; plural=(n > 1);"
  | _ -> (
    match List.hd (String.split_on_char '-' lang) with
    | "ja" | "zh" | "ko" | "vi" | "th" | "id" | "ms" | "lo" | "my" -> "nplurals=1; plural=0;"
    | "fr" | "hy" | "fa" | "hi" | "am" -> "nplurals=2; plural=(n > 1);"
    | "ru" | "uk" | "be" | "sr" | "hr" | "bs" -> slavic
    | "pl" -> "nplurals=3; plural=(n==1 ? 0 : n%10>=2 && n%10<=4 && (n%100<10 || n%100>=20) ? 1 : 2);"
    | "cs" | "sk" -> "nplurals=3; plural=(n==1 ? 0 : n>=2 && n<=4 ? 1 : 2);"
    | "ro" -> "nplurals=3; plural=(n==1 ? 0 : n==0 || (n%100>0 && n%100<20) ? 1 : 2);"
    | "lt" -> "nplurals=3; plural=(n%10==1 && n%100!=11 ? 0 : n%10>=2 && (n%100<10 || n%100>=20) ? 1 : 2);"
    | "lv" -> "nplurals=3; plural=(n%10==1 && n%100!=11 ? 0 : n!=0 ? 1 : 2);"
    | "sl" -> "nplurals=4; plural=(n%100==1 ? 0 : n%100==2 ? 1 : n%100==3 || n%100==4 ? 2 : 3);"
    | "ga" -> "nplurals=5; plural=(n==1 ? 0 : n==2 ? 1 : n<7 ? 2 : n<11 ? 3 : 4);"
    | "ar" -> "nplurals=6; plural=(n==0 ? 0 : n==1 ? 1 : n==2 ? 2 : n%100>=3 && n%100<=10 ? 3 : n%100>=11 ? 4 : 5);"
    | _ -> "nplurals=2; plural=(n != 1);")

let new_file ~folder ~written_in lang =
  let rule = plural_of lang in
  let head = [ (source_language, written_in); ("Language", lang); ("MIME-Version", "1.0"); ("Content-Type", "text/plain; charset=UTF-8"); ("Content-Transfer-Encoding", "8bit"); ("Plural-Forms", rule) ] in
  { lang; path = Filename.concat folder (lang ^ ".po"); plural = Result.get_ok (Plural.parse rule); po = { head; head_comments = []; entries = [] } }

let translated file = List.filter (fun (e : Po.entry) -> Po.is_translated e && not e.gone) file.po.entries

(* The addresses come first, so that the server sees at once whether there are some. One long text for each language: OCaml compiles that at once, and a table of so many would take it seconds *)
let to_ocaml t =
  let entry e = Po.key_of e ^ "\001" ^ String.concat "\002" e.Po.translated in
  let file f = Printf.sprintf "(%S, %s, %S);\n" f.lang (Plural.to_ocaml f.plural) (String.concat "\000" (List.map entry (let addresses, texts = List.partition is_address (translated f) in addresses @ texts))) in
  if t.files = [] then "" else Printf.sprintf "let () = Fennec.Translations.embed ~written_in:%S [\n%s]\n" t.written_in (String.concat "" (List.map file t.files))

let js_text text =
  let out = Buffer.create (String.length text + 2) in
  Buffer.add_char out '"';
  let n = String.length text in
  let rec go i =
    if i < n then begin
      let c = String.get_utf_8_uchar text i in
      (match text.[i] with
      | '"' -> Buffer.add_string out "\\\""
      | '\\' -> Buffer.add_string out "\\\\"
      | '\n' -> Buffer.add_string out "\\n"
      | '<' -> Buffer.add_string out "\\x3c"
      | c when Char.code c < 32 -> Buffer.add_string out (Printf.sprintf "\\x%02x" (Char.code c))
      | _ -> Buffer.add_utf_8_uchar out (Uchar.utf_decode_uchar c));
      go (i + Uchar.utf_decode_length c)
    end
  in
  go 0;
  Buffer.add_char out '"';
  Buffer.contents out

let to_js file ~script =
  let is_in = match script with None -> fun _ -> true | Some script ->
      let said = Js_texts.all script in
      let has_addresses = lazy (Hashtbl.fold (fun text () found -> found || List.mem ":lang" (String.split_on_char '/' text)) said false) in
      fun (e : Po.entry) -> if is_address e then Lazy.force has_addresses else Hashtbl.mem said e.text || (List.mem "Fennec" e.places && Hashtbl.mem said (Own.in_a_script e.text)) in
  let entry (e : Po.entry) =
    js_text (Po.key_of e) ^ ":" ^ match e.translated with [ one ] when e.many = None -> js_text one | forms -> "[" ^ String.concat "," (List.map js_text forms) ^ "]"
  in
  Printf.sprintf "globalThis.fennec_texts={form:%s,texts:{__proto__:null,%s}};\n" (Plural.to_js file.plural) (String.concat ",\n" (List.map entry (List.filter is_in (translated file))))

let%fixture de = {|msgid ""
msgstr ""
"Plural-Forms: nplurals=2; plural=(n != 1);\n"

msgid "Open"
msgstr "Öffnen"

msgctxt "state"
msgid "Open"
msgstr "Offen"

msgid "{n} item"
msgid_plural "{n} items"
msgstr[0] "ein Ding"
msgstr[1] "{n} Dinge"

msgid "Close it"
msgstr "Schließ es"

msgid "Never translated"
msgstr ""
|}

let%fixture reading files = Hunt_unit.with_files (List.map (fun (name, text) -> ("texts/" ^ name, text)) files) @@ fun root -> read (Filename.concat root "texts")
let%fixture german () = List.hd (Result.get_ok (reading [ ("de.po", de) ])).files
let%fixture said ?many ?context ?(line = 1) text : Said.t = { text; many; context; file = "a.mlx"; line }

let%test "a language is a file, and the code has one of its own" =
  langs (Result.get_ok (reading [ ("de.po", de); ("pt-BR.po", ""); (".de.po.swp", "?"); ("notes.txt", "") ])) = [ "en"; "de"; "pt-BR" ]
  && langs (Result.get_ok (reading [ ("en.po", "msgid \"\"\nmsgstr \"X-Source-Language: de\\n\"") ])) = [ "de"; "en" ]

let%test_unit "what is wrong in a file is told with its line" =
  let told files what = Hunt_unit.check what (match reading files with Error why -> Hunt_unit.contains why what | Ok _ -> false) in
  told [ ("de.po", "msgid \"Hi {name}\"\nmsgstr \"Hallo\"") ] "\"Hallo\" has no {name}";
  told [ ("de.po", "msgid \"Hi {name}\"\nmsgstr \"Hallo {nme}\"") ] "de.po\", line 1:\nError: \"Hallo {nme}\" has {nme}";
  told [ ("de.po", "msgid \"Read <a>it</a>\"\nmsgstr \"Lies es\"") ] "has no <a>";
  told [ ("de.po", "msgid \"{n} a\"\nmsgid_plural \"{n} b\"\nmsgstr[0] \"c\"") ] "has 1 forms here";
  told [ ("en.po", "") ] "the code itself is in en";
  told [ ("german.po", "") ] "called like its language";
  told [ ("de.po", "msgid \"\"\nmsgstr \"X-Source-Language: en\\n\""); ("fr.po", "msgid \"\"\nmsgstr \"X-Source-Language: de\\n\"") ] "one language"

let%test "what is said and nobody has translated" =
  List.map (fun (s : Said.t) -> s.text) (missing (german ()) [ said "Open"; said "Never translated"; said "New"; said "New"; said ~context:"door" "Open"; said "Close it" ~many:"Close them" ])
  = [ "Never translated"; "New"; "Open"; "Close it" ]

let%test "what is said is put into the file, and what is said no more stays for the day that it comes back" =
  let after = merged (german ()) [ said "New {n}" ~many:"New ones" ~line:3; said "Open" ~line:4; said "Close it!" ~line:5; said "Open" ~line:9 ] in
  let shown = List.map (fun (e : Po.entry) -> (Po.key_of e, e.translated, e.places, e.fuzzy, e.gone)) after.po.entries in
  shown
  = [ ("New {n}", [ ""; "" ], [ "a.mlx:3" ], false, false); ("Open", [ "Öffnen" ], [ "a.mlx:4"; "a.mlx:9" ], false, false); ("Close it!", [ "Schließ es" ], [ "a.mlx:5" ], true, false);
      ("state\004Open", [ "Offen" ], [], false, true); ("{n} item", [ "ein Ding"; "{n} Dinge" ], [], false, true); ("Close it", [ "Schließ es" ], [], false, true) ]
  && List.length (missing after [ said "Close it!" ]) = 1
  && let back = merged after [ said ~context:"state" "Open" ] in Po.is_translated (List.hd back.po.entries) && not (List.hd back.po.entries).gone

let%test "the rules for numbers of the languages are rules" =
  List.for_all (fun lang -> Result.is_ok (Plural.parse (plural_of lang))) [ "pt-BR"; "ja"; "fr"; "ru"; "pl"; "cs"; "ro"; "lt"; "lv"; "sl"; "ga"; "ar"; "de" ]

let%test "a page gets what its script says, whichever way that is written there" =
  let js = to_js (german ()) ~script:(Some {|var a="Open",b='Close\x20it',c="{n} it";|}) in
  js = "globalThis.fennec_texts={form:n=>+(n!=1),texts:{__proto__:null,\"Open\":\"Öffnen\",\n\"state\\x04Open\":\"Offen\",\n\"Close it\":\"Schließ es\"}};\n"
  && Hunt_unit.contains (to_js (german ()) ~script:None) {|"{n} item":["ein Ding","{n} Dinge"]|}

let%fixture address name said = Printf.sprintf "msgctxt \"address\"\nmsgid %S\nmsgstr %S\n\n" name said

let%test_unit "an address means one page" =
  let told entries what = Hunt_unit.check what (match reading [ ("de.po", String.concat "" entries) ] with Error why -> Hunt_unit.contains why what | Ok _ -> what = "") in
  told [ address "zodiac" "sternzeichen"; address "moon" "mond"; address "planets/moon" "der-mond"; address "tarot/moon" "der-mond"; address "tarot" "tarot" ] "";
  told [ address "moon" "mond"; address "luna" "mond" ] "\"mond\" would be the address of \"moon\" and of \"luna\"";
  told [ address "planets/moon" "mond"; address "tarot/luna" "mond" ] "";
  told [ address "sun" "star"; address "star" "stern" ] "\"star\" cannot be the address of \"sun\"";
  told [ address "sun" "die/sonne" ] "has no slash";
  told [ address "a/b/c" "x" ] "or of two"

let%test "the names of pages come into the file, and an address is never said no more" =
  let file = List.hd (Result.get_ok (reading [ ("de.po", address "aries" "widder" ^ address "planets/moon" "mond" ^ de) ])).files in
  let after = merged ~names:[ "zodiac"; "aries"; "moon" ] file [ said "Open" ] in
  List.filteri (fun i _ -> i < 4) (List.map (fun (e : Po.entry) -> (e.text, e.translated, e.gone)) after.po.entries)
  = [ ("aries", [ "widder" ], false); ("planets/moon", [ "mond" ], false); ("zodiac", [ "" ], false); ("Open", [ "Öffnen" ], false) ]
  && Hunt_unit.contains (to_ocaml { written_in = "en"; files = [ after ] }) {|"address\004aries\001widder|}
  && Hunt_unit.contains (to_js after ~script:(Some {|at("/:lang/zodiac")|})) {|"address\x04aries":"widder"|} && not (Hunt_unit.contains (to_js after ~script:(Some {|at("/zodiac")|})) "widder")
