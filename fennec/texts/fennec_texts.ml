module Addresses = Addresses

type source = { lang : unit -> string; all : string list; find : string -> string array option; form : int -> int; here : string -> string option }

let source = ref { lang = (fun () -> "en"); all = [ "en" ]; find = (fun _ -> None); form = (fun _ -> 0); here = (fun _ -> None) }
let lang () = !source.lang ()
let all () = !source.all
let here lang = match !source.here lang with Some address -> address | None -> "?lang=" ^ lang
let key ?context text = match context with Some context -> context ^ "\004" ^ text | None -> text

let say text = match !source.find text with Some forms -> forms.(0) | None -> text
let say_in context text = match !source.find (key ~context text) with Some forms -> forms.(0) | None -> text

let count ?context one many n =
  match !source.find (key ?context one) with
  | Some forms -> forms.(min (Array.length forms - 1) (!source.form n))
  | None -> if abs n = 1 then one else many

external format_float : string -> float -> string = "caml_format_float"

(* what stands between three digits, and in front of the decimals *)
let signs lang =
  match lang with
  | "de-CH" | "de-LI" -> ("\u{2019}", ".")
  | "es-MX" | "es-US" -> (",", ".")
  | _ -> (
    match List.hd (String.split_on_char '-' lang) with
    | "de" | "es" | "it" | "nl" | "pt" | "tr" | "id" | "da" | "el" | "ro" | "hr" | "sl" | "sr" | "bs" | "vi" | "ca" | "is" -> (".", ",")
    | "fr" | "pl" | "cs" | "sk" | "ru" | "uk" | "be" | "sv" | "nb" | "nn" | "no" | "fi" | "hu" | "bg" | "lt" | "lv" | "et" -> ("\u{a0}", ",")
    | _ -> (",", "."))

let number ?(decimals = 0) value =
  let between, point = signs (lang ()) in
  let digits = format_float ("%." ^ string_of_int decimals ^ "f") (Float.abs value) in
  let whole, rest = match String.index_opt digits '.' with Some i -> (String.sub digits 0 i, point ^ String.sub digits (i + 1) (String.length digits - i - 1)) | None -> (digits, "") in
  let rec threes n = if n <= 3 then [ String.sub whole 0 n ] else String.sub whole (n - 3) 3 :: threes (n - 3) in
  let is_nothing = String.for_all (fun c -> c = '0' || c = '.') digits in
  (if value < 0. && not is_nothing then "-" else "") ^ String.concat between (List.rev (threes (String.length whole))) ^ rest

let%test "a number as it is written where somebody reads it" =
  let before = !source in
  let in_ said ?decimals n = source := { before with lang = (fun () -> said) }; let text = number ?decimals n in source := before; text in
  in_ "en" 1234567. = "1,234,567" && in_ "de" ~decimals:2 1234.5 = "1.234,50" && in_ "fr" 1000. = "1\u{a0}000" && in_ "en" ~decimals:2 (-0.004) = "0.00" && in_ "en" (-999.) = "-999" && in_ "de-CH" ~decimals:1 12345.6 = "12\u{2019}345.6"

let is_of_a_name = function 'a' .. 'z' | '0' .. '9' | '_' -> true | _ -> false

(* the name that begins here, if [close] comes behind it *)
let name_at text from close =
  let n = String.length text in
  let rec stop i = if i < n && is_of_a_name text.[i] then stop (i + 1) else i in
  let i = stop from in
  if i > from && i < n && text.[i] = close && not (text.[from] >= '0' && text.[from] <= '9') then Some (String.sub text from (i - from)) else None

(* What a text is made of. A brace or a < that begins none of it is one. *)
type 'a part = Words of string | Hole of string | Mark of string * 'a part list

let find_from text from part =
  let n = String.length text and k = String.length part in
  let rec go i = if i + k > n then None else if String.sub text i k = part then Some i else go (i + 1) in
  go from

let rec parts text =
  let n = String.length text in
  let words from upto rest = if upto > from then Words (String.sub text from (upto - from)) :: rest else rest in
  let rec go from i =
    if i >= n then words from n []
    else
      match text.[i] with
      | '{' -> (
        match name_at text (i + 1) '}' with
        | Some name -> let next = i + String.length name + 2 in words from i (Hole name :: go next next)
        | None -> go from (i + 1))
      | '<' -> (
        match name_at text (i + 1) '>' with
        | None -> go from (i + 1)
        | Some name -> (
          let inner = i + String.length name + 2 and close = "</" ^ name ^ ">" in
          match find_from text inner close with
          | None -> go from (i + 1)
          | Some stop -> let next = stop + String.length close in words from i (Mark (name, parts (String.sub text inner (stop - inner))) :: go next next)))
      | _ -> go from (i + 1)
  in
  go 0 0

let given name values = match List.assoc_opt name values with Some value -> value | None -> "{" ^ name ^ "}"

let fill text values =
  if not (String.contains text '{') then text
  else
    let rec write = function Words words -> words | Hole name -> given name values | Mark (name, inner) -> "<" ^ name ^ ">" ^ String.concat "" (List.map write inner) ^ "</" ^ name ^ ">" in
    String.concat "" (List.map write (parts text))

(* the numbers of a sentence as {n}, {n2}, … *)
let numbers_out text =
  let n = String.length text and out = Buffer.create 64 in
  let is_digit i = i < n && text.[i] >= '0' && text.[i] <= '9' in
  let rec stop i = if is_digit i || (i < n && text.[i] = '.' && is_digit (i + 1)) then stop (i + 1) else i in
  let rec go i values =
    if i >= n then List.rev values
    else if is_digit i || (text.[i] = '-' && is_digit (i + 1)) then begin
      let upto = stop (i + 1) in
      let name = if values = [] then "n" else "n" ^ string_of_int (List.length values + 1) in
      Buffer.add_string out ("{" ^ name ^ "}");
      go upto ((name, String.sub text i (upto - i)) :: values)
    end
    else (Buffer.add_char out text.[i]; go (i + 1) values)
  in
  let values = go 0 [] in
  (Buffer.contents out, values)

let known text =
  let first = function Some forms -> Some forms.(0) | None -> None in
  let found key values = Option.map (fun text -> fill text values) (first (!source.find key)) in
  let behind_the_colon () =
    Option.bind (find_from text 0 ": ") (fun i -> found (String.sub text 0 (i + 2) ^ "{it}") [ ("it", String.sub text (i + 2) (String.length text - i - 2)) ])
  in
  let with_numbers () = match numbers_out text with _, [] -> None | key, values -> found key values in
  match first (!source.find text) with
  | Some text -> text
  | None -> ( match behind_the_colon () with Some text -> text | None -> Option.value (with_numbers ()) ~default:text)

let pieces ~text:say text values functions =
  let rec of_part = function
    | Words words -> say words
    | Hole name -> say (given name values)
    | Mark (name, inner) -> ( let inner = List.map of_part inner in match List.assoc_opt name functions with Some f -> f inner | None -> say "" )
  in
  List.map of_part (parts text)

let once names = List.rev (List.fold_left (fun known name -> if List.mem name known then known else name :: known) [] names)
let rec holes_of parts = List.concat_map (function Words _ -> [] | Hole name -> [ name ] | Mark (_, inner) -> holes_of inner) parts
let rec marks_of parts = List.concat_map (function Words _ | Hole _ -> [] | Mark (name, inner) -> name :: marks_of inner) parts
let words text = List.filter_map (function Words words -> Some words | _ -> None) (parts text)
let holes text = once (holes_of (parts text))
let marks text = once (marks_of (parts text))

let%test "what a text wants, and what only looks like it" =
  holes "Hi {name}, {n} of {name}: { }, {Name}, {2}, {a b}, {" = [ "name"; "n" ]
  && marks "Read <a>the {n} <b>terms</b></a>, 1 < 2, <br>, <i>" = [ "a"; "b" ]
  && holes "Read <a>the {n} terms</a>" = [ "n" ]

let%test "it is filled in, and what is filled in is not read again" =
  fill "Hi {name}, {n} left" [ ("name", "{n} <a>x</a>"); ("n", "3") ] = "Hi {n} <a>x</a>, 3 left" && fill "{x}" [] = "{x}" && fill "1 < 2 {" [] = "1 < 2 {"

let%test "a part of it is given to its function, as text: no value can bring one" =
  String.concat "|" (pieces ~text:String.uppercase_ascii "I read <a>the {what}</a>." [ ("what", "<a>") ] [ ("a", fun inner -> "[" ^ String.concat "+" inner ^ "]") ]) = "I READ |[THE +<A>]|."

let%fixture speaking find f =
  let before = !source in
  source := { lang = (fun () -> "de"); all = [ "en"; "de" ]; find = (fun key -> List.assoc_opt key find); form = (fun n -> if n = 1 then 0 else 1); here = (fun _ -> None) };
  Fun.protect ~finally:(fun () -> source := before) f

let%test "in the language of the page, and as it stands in the code where nobody has translated it" =
  say "Open" = "Open" && count "{n} item" "{n} items" 1 = "{n} item" && count "{n} item" "{n} items" 0 = "{n} items"
  && speaking [ ("Open", [| "Öffnen" |]); ("state\004Open", [| "Offen" |]); ("{n} item", [| "{n} Ding"; "{n} Dinge" |]) ] @@ fun () ->
     [ say "Open"; say_in "state" "Open"; say_in "door" "Open"; say "Close"; count "{n} item" "{n} items" 1; count "{n} item" "{n} items" 7; lang () ]
     = [ "Öffnen"; "Offen"; "Open"; "Close"; "{n} Ding"; "{n} Dinge"; "de" ]

let%test "a sentence that is made already is found again, whatever stands in it" =
  let before = !source in
  let table = [ ("is required", "fehlt"); ("at most {n} characters", "höchstens {n} Zeichen"); ("Taken: {it}", "Vergeben: {it}"); ("from {n} to {n2}", "von {n} bis {n2}") ] in
  source := { before with find = (fun key -> Option.map (fun text -> [| text |]) (List.assoc_opt key table)) };
  let said = List.map known [ "is required"; "at most 90 characters"; "Taken: a1@b2.org"; "from -3 to 4.5"; "höchstens 90 Zeichen"; "no 7 of ours: so" ] in
  source := before;
  said = [ "fehlt"; "höchstens 90 Zeichen"; "Vergeben: a1@b2.org"; "von -3 bis 4.5"; "höchstens 90 Zeichen"; "no 7 of ours: so" ]
