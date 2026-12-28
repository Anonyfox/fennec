let places = [ "server.ml"; "collections"; "lib"; "workflows"; "services"; "migrations"; "web" ]
let said () =
  let sources = Said.sources places in
  let is_in (_, source) word =
    let k = String.length word in
    let rec from i = match String.index_from_opt source i word.[0] with Some i -> (i + k <= String.length source && String.sub source i k = word) || from (i + 1) | None -> false in
    from 0
  in
  List.concat_map (fun (file, source) -> Said.in_text ~file source) sources @ Own.said (fun word -> List.exists (fun source -> is_in source word) sources)
let texts n = if n = 1 then "1 text" else Printf.sprintf "%d texts" n

let shown (said : Said.t) =
  let words = String.concat " " (List.filter (( <> ) "") (String.split_on_char ' ' (String.map (function '\n' -> ' ' | c -> c) said.text))) in
  if String.length words <= 50 then "\"" ^ words ^ "\""
  else
    let rec whole at = if at > 0 && Char.code words.[at] land 0xC0 = 0x80 then whole (at - 1) else at in
    "\"" ^ String.sub words 0 (whole 47) ^ "…\""

let lacking (t : Texts.t) =
  if t.files = [] then []
  else
    let said = said () in
    List.filter_map
      (fun (file : Texts.file) ->
        match Texts.missing file said with
        | [] -> None
        | first :: _ as all ->
          let new_ = List.filter (fun said -> not (List.exists (fun e -> Po.key_of e = Said.key said) file.po.entries)) all in
          let hint =
            if new_ = [] then Printf.sprintf "It waits in line %d of that file." (Texts.line_of file first)
            else "`fennec texts` writes into the file what is new."
          in
          Some
            (Printf.sprintf "File \"%s\", line %d, characters 0-0:\nWarning: %s has no translation for %s, first of all %s. %s"
               (if Own.is_own first then file.path else first.file)
               (if Own.is_own first then 1 else first.line)
               file.path
               (texts (List.length all)) (shown first) hint))
      t.files

let save (file : Texts.file) =
  let text = Po.print file.po in
  let before = if Sys.file_exists file.path then In_channel.with_open_bin file.path In_channel.input_all else "" in
  if text <> before then Out_channel.with_open_bin file.path (fun out -> output_string out text);
  text <> before

(* An app that says its language in a layout is written in that one, most likely, and will still be read in it after it is translated *)
let language_of_the_layouts () =
  let apps = match Sys.readdir "web/apps" with apps -> List.sort compare (Array.to_list apps) | exception Sys_error _ -> [] in
  List.find_map
    (fun app ->
      let file = Printf.sprintf "web/apps/%s/layout.mlx" app in
      match In_channel.with_open_bin file In_channel.input_all with
      | exception Sys_error _ -> None
      | layout -> List.find_map (fun line -> try Scanf.sscanf line "let lang = %S" (fun lang -> Some (file, lang)) with Scanf.Scan_failure _ | End_of_file | Failure _ -> None) (String.split_on_char '\n' layout))
    apps

let ( let* ) = Result.bind

(* What the pages below lang_/ are called, which is what their addresses say until somebody translates it *)
let names_of_pages () =
  let open Fennec_layout in
  let rec behind = function Fur_tools.Routes.Param "lang" :: rest -> rest | _ :: rest -> behind rest | [] -> [] in
  let name = function Fur_tools.Routes.Literal name when not (String.contains name '.') -> Some name | _ -> None in
  match Model.read "." with
  | model -> Ok (List.sort_uniq compare (List.concat_map (fun (app : Model.app) -> List.concat_map (fun (page : Model.page) -> List.filter_map name (behind page.segments)) app.pages) model.apps))
  | exception Failure why -> Error why

let run wanted =
  let* texts_there = Texts.read "texts" in
  let layout = language_of_the_layouts () in
  let written_in = match (texts_there.files, layout) with [], Some (_, lang) -> lang | _ -> texts_there.written_in in
  let* () =
    match List.find_opt (fun lang -> not (Texts.is_a_language lang)) wanted with
    | Some lang -> Error (Printf.sprintf "%s is no language. They are called like this: de, fr, pt-BR" lang)
    | None when written_in = "en" && List.mem "en" wanted -> Error (Printf.sprintf "the code itself is in %s, so there is nothing to translate" written_in)
    | None -> Ok ()
  in
  let new_ = List.filter (fun lang -> not (List.exists (fun (file : Texts.file) -> file.lang = lang) texts_there.files)) (List.sort_uniq compare wanted) in
  let files = texts_there.files @ List.map (Texts.new_file ~folder:"texts" ~written_in) new_ in
  let said = said () in
  let* names = names_of_pages () in
  if files = [] then Error (Printf.sprintf "there is no file in texts/ yet, and %s in the code. Say the languages: fennec texts de fr" (texts (List.length (Texts.once said))))
  else begin
    if not (Sys.file_exists "texts") then Sys.mkdir "texts" 0o755;
    let one (file : Texts.file) =
      let after = Texts.merged ~names file said in
      let is_new = not (Sys.file_exists file.path) in
      let changed = save after in
      let left = Texts.missing after said in
      Printf.sprintf "%s: %s, %s%s\n" file.path
        (texts (List.length (Texts.once (Texts.for_ file said))))
        (match left with [] -> "all translated" | first :: _ -> Printf.sprintf "%d to translate, from line %d on" (List.length left) (Texts.line_of after first))
        (if is_new then ". The file is new" else if changed then "" else ". Nothing has changed")
    in
    let told = String.concat "" (List.map one files) in
    let stays = match layout with Some (file, lang) when List.exists (fun (file : Texts.file) -> file.lang <> written_in) files -> Printf.sprintf "%s says `let lang = %S`, so all of its visitors get that. Without the line each gets their own.\n" file lang | _ -> "" in
    Ok (told ^ stays)
  end

let%fixture in_an_app files f =
  Hunt_unit.with_files files @@ fun root ->
  let before = Sys.getcwd () in
  Sys.chdir root;
  Fun.protect f ~finally:(fun () -> Sys.chdir before)

let%fixture reading file = In_channel.with_open_bin file In_channel.input_all

let%test_unit "a new language has a file with all that is said, and what is new later comes into it" =
  let part text = ("web/components/cart.mlx", text) in
  in_an_app [ part "let make () = <p>{t \"Cart\"}</p>\n"; ("lib/money.ml", "let free () = t \"free\"\n"); ("seed/demo.ml", "let x = t \"made up\"") ] @@ fun () ->
  Hunt_unit.check "none is there" (match run [] with Error why -> Hunt_unit.contains why "2 texts in the code" | Ok _ -> false);
  Hunt_unit.check_eq ~show:(function Ok s | Error s -> s) "what it says" ~expected:(Ok "texts/de.po: 2 texts, 2 to translate, from line 11 on. The file is new\n") ~got:(run [ "de" ]);
  let file = reading "texts/de.po" in
  Hunt_unit.check "the file" (Hunt_unit.contains file "\"X-Source-Language: en\\n\"" && Hunt_unit.contains file "#: lib/money.ml:1\nmsgid \"free\"\nmsgstr \"\"\n" && not (Hunt_unit.contains file "made up"));
  Hunt_unit.check "again" (run [] = Ok "texts/de.po: 2 texts, 2 to translate, from line 11 on. Nothing has changed\n");
  let lacks = lacking (Result.get_ok (Texts.read "texts")) in
  Hunt_unit.check "it is told as a warning" (lacks = [ "File \"lib/money.ml\", line 1, characters 0-0:\nWarning: texts/de.po has no translation for 2 texts, first of all \"free\". It waits in line 11 of that file." ]);
  Out_channel.with_open_bin "lib/money.ml" (fun file -> output_string file "let free () = t \"for nothing — today\"\n");
  Hunt_unit.check "and one that is new" (match lacking (Result.get_ok (Texts.read "texts")) with [ told ] -> Hunt_unit.contains told "\"for nothing — today\". `fennec texts` writes" | _ -> false);
  Hunt_unit.check "no language" (Result.is_error (run [ "german" ]) && Result.is_error (run [ "en" ]))

let%test "the pages of an app in several languages are there to get an address in each" =
  in_an_app [ ("web/apps/site/layout.mlx", ""); ("web/apps/site/imprint.mlx", ""); ("web/apps/site/lang_/zodiac/index.mlx", ""); ("web/apps/site/lang_/zodiac/sign_.mlx", ""); ("web/apps/site/lang_/feed_xml.ml", "") ] @@ fun () ->
  let told = run [ "de" ] and file = reading "texts/de.po" in
  Result.is_ok told && Hunt_unit.contains file "msgctxt \"address\"\nmsgid \"zodiac\"\nmsgstr \"\"\n" && not (Hunt_unit.contains file "imprint" || Hunt_unit.contains file "sign" || Hunt_unit.contains file "feed")

let%test "an app that says its language is written in it" =
  in_an_app [ ("web/apps/shop/layout.mlx", "let lang = \"de\"\nlet view = <p>{t \"Korb\"}</p>") ] @@ fun () ->
  match run [ "en" ] with Ok told -> Hunt_unit.contains told "`let lang = \"de\"`" && Hunt_unit.contains (reading "texts/en.po") "X-Source-Language: de" | Error _ -> false

let%test "an app in German alone needs from texts/ what Fennec says, and no choice of languages" =
  in_an_app [ ("web/apps/shop/layout.mlx", "let lang = \"de\""); ("web/apps/shop/order.mlx", "let view = t \"Bestellen\"\nlet submit () t = redirect t") ] @@ fun () ->
  let told = Result.get_ok (run [ "de" ]) and file = reading "texts/de.po" in
  Hunt_unit.contains told "texts, all translated" && (not (Hunt_unit.contains told "let lang")) && Hunt_unit.contains file "msgstr \"fehlt\"" && (not (Hunt_unit.contains file "Bestellen"))
  && Texts.langs (Result.get_ok (Texts.read "texts")) = [ "de" ]
