module Conn = Paw.Conn

type texts = (string, string array) Hashtbl.t
module Addresses = Fennec_texts.Addresses

type file = { lang : string; form : int -> int; packed : string; texts : texts option Atomic.t; names : Addresses.names option Atomic.t }

let written_in = ref "en"
let files : file list ref = ref []

let unpack packed : texts =
  let entries = String.split_on_char '\000' packed in
  let texts = Hashtbl.create (List.length entries) in
  List.iter
    (fun entry ->
      match String.index_opt entry '\001' with
      | Some i -> Hashtbl.replace texts (String.sub entry 0 i) (Array.of_list (String.split_on_char '\002' (String.sub entry (i + 1) (String.length entry - i - 1))))
      | None -> ())
    entries;
  texts

(* Made when somebody reads that language for the first time. Two who do so at once both make it, and one of them is kept *)
let texts_of file =
  match Atomic.get file.texts with
  | Some texts -> texts
  | None -> let texts = unpack file.packed in Atomic.set file.texts (Some texts); texts

let of_addresses = Fennec_texts.key ~context:Addresses.context ""

(* they are the first texts of a file that has some *)
let names_of file =
  match Atomic.get file.names with
  | Some _ as names -> names
  | None when String.starts_with ~prefix:of_addresses file.packed ->
    let said = Hashtbl.create 64 and meant = Hashtbl.create 64 in
    let from = String.length of_addresses in
    let add key forms =
      if String.starts_with ~prefix:of_addresses key then begin
        let (name, address), (back, code) = Addresses.pair ~encode:Paw.Path.encode (String.sub key from (String.length key - from), forms.(0)) in
        Hashtbl.replace said name address; Hashtbl.replace meant back code
      end
    in
    Hashtbl.iter add (texts_of file);
    let names = Some { Addresses.said = Hashtbl.find_opt said; meant = Hashtbl.find_opt meant } in
    Atomic.set file.names names; names
  | None -> None

(* what stands before the language in the addresses of the apps *)
(* At the root it always is one: whoever links to a page before a server knows its pages, as a test does, gets the same address *)
let below = ref [ "" ]
let have_a_language_below part = if not (List.mem part !below) then below := part :: !below
let names lang = Option.bind (List.find_opt (fun file -> file.lang = lang) !files) names_of
let written path = Addresses.write ~below:!below names path
let read path = Addresses.read ~below:!below names path

let all () = !written_in :: List.filter (( <> ) !written_in) (List.map (fun file -> file.lang) !files)
let has_texts lang = List.exists (fun file -> file.lang = lang) !files
let is_one lang = lang = !written_in || has_texts lang
(* whether a visitor has a choice *)
let several () = List.exists (fun file -> file.lang <> !written_in) !files

(* what a browser asks for, the best first, among what there is. de-AT is happy with de, and pt with pt-BR *)
let asked_for header =
  let one part =
    match List.map String.trim (String.split_on_char ';' part) with
    | [] | "" :: _ -> None
    | lang :: more ->
      let weight = List.find_map (fun it -> if String.starts_with ~prefix:"q=" it then float_of_string_opt (String.sub it 2 (String.length it - 2)) else None) more in
      Some (String.lowercase_ascii lang, Option.value weight ~default:1.)
  in
  let wanted = List.stable_sort (fun (_, a) (_, b) -> compare b a) (List.filter (fun (_, weight) -> weight > 0.) (List.filter_map one (String.split_on_char ',' header))) in
  let first lang = List.hd (String.split_on_char '-' lang) in
  let there = List.map (fun lang -> (String.lowercase_ascii lang, lang)) (all ()) in
  let find (lang, _) =
    match List.assoc_opt lang there with Some _ as found -> found | None -> List.find_map (fun (low, there) -> if first low = first lang then Some there else None) there
  in
  List.find_map find wanted

let app_says : (unit -> string option) Paw.Assigns.key = Paw.Assigns.key "fennec.lang.app"
let chosen : string Paw.Assigns.key = Paw.Assigns.key "fennec.lang"
let of_app conn says = ignore (Conn.assign conn app_says says)
let cookie = "lang"

(* where a page has its language, though there is no page: /de/nothing is not there in German *)
let of_no_page path =
  let after part =
    let start = part ^ "/" in
    if String.starts_with ~prefix:start path then
      let rest = String.sub path (String.length start) (String.length path - String.length start) in
      Some (List.hd (String.split_on_char '/' rest))
    else None
  in
  List.find_opt is_one (List.filter_map after !below)

let in_the_address conn =
  if not (several ()) then None else match Conn.path_param conn "lang" with Some _ as lang -> lang | None -> of_no_page (Conn.path conn)

let is_there conn = match in_the_address conn with Some lang -> is_one lang | None -> true

let differs_by_visitor conn =
  let vary (answer : Paw.Http.response) = { answer with headers = Paw.Headers.add answer.headers "vary" "Accept-Language, Cookie" } in
  ignore (Conn.before_send conn vary)

let of_the_visitor conn =
  if not (several ()) then !written_in
  else begin
    differs_by_visitor conn;
    let first_there = List.find_map (fun said -> match said with Some lang when is_one lang -> Some lang | _ -> None) in
    match first_there [ Conn.query conn "lang"; Conn.cookie conn cookie; Option.bind (Conn.req_header conn "accept-language") asked_for ] with Some lang -> lang | None -> !written_in
  end

let choose conn =
  match in_the_address conn with
  | Some lang when is_one lang -> lang
  | _ -> ( match Option.bind (Conn.get conn app_says) (fun says -> says ()) with Some lang -> lang | None -> of_the_visitor conn)

let of_conn conn =
  match Conn.get conn chosen with
  | Some lang -> lang
  | None -> let lang = choose conn in ignore (Conn.assign conn chosen lang); lang

let said : string option Eio.Fiber.key = Eio.Fiber.create_key ()
let said_without_eio = ref None
let of_fiber () = match Eio.Fiber.get said with found -> Some found | exception Stdlib.Effect.Unhandled _ -> None

let during lang f =
  match of_fiber () with
  | Some _ -> Eio.Fiber.with_binding said (Some lang) f
  | None ->
    let before = !said_without_eio in
    said_without_eio := Some lang;
    Fun.protect f ~finally:(fun () -> said_without_eio := before)

let lang () =
  match match of_fiber () with Some found -> Option.join found | None -> !said_without_eio with
  | Some lang -> lang
  | None -> ( match Conn.current () with Some conn -> of_conn conn | None -> !written_in)

(* the address of the same page in another language, if the language stands in it *)
let in_language conn lang =
  Option.bind (Conn.route conn) (fun pattern ->
      let names = String.split_on_char '/' pattern and here = String.split_on_char '/' (Conn.path conn) in
      let rec swap = function ":lang" :: _, _ :: rest -> Some (lang :: rest) | _ :: names, name :: rest -> Option.map (List.cons name) (swap (names, rest)) | _ -> None in
      Option.map (fun names -> written (String.concat "/" names)) (swap (names, here)))

let file_of_now () = let now = lang () in List.find_opt (fun file -> file.lang = now) !files

let as_written pattern =
  let language = "/:lang/" in
  let rec at i = if i + String.length language > String.length pattern then None else if String.sub pattern i (String.length language) = language then Some i else at (i + 1) in
  match at 0 with
  | None -> [ pattern ]
  | Some i ->
    let below = String.sub pattern 0 i and rest = String.sub pattern (i + String.length language) (String.length pattern - i - String.length language) in
    let in_ file =
      let address = Addresses.write ~below:[ "" ] (fun _ -> names_of file) ("/_/" ^ rest) in
      below ^ language ^ String.sub address 3 (String.length address - 3)
    in
    List.sort_uniq compare (pattern :: List.map in_ !files)

(* where nothing is translated nobody asks who reads *)
let find key = if !files = [] then None else Option.bind (file_of_now ()) (fun file -> Hashtbl.find_opt (texts_of file) key)
let form n = match file_of_now () with Some file -> file.form (abs n) | None -> 0
let tell () =
  Fennec_texts.source := { lang; all = all (); find; form; here = (fun lang -> Option.bind (Conn.current ()) (fun conn -> in_language conn lang)) };
  let has_addresses file = String.starts_with ~prefix:of_addresses file.packed in
  Fur.Router.spelling := if List.exists has_addresses !files then { read; write = written } else { read = Fun.id; write = Fun.id };
  Fur.Time.say := if !files = [] then Fun.id else Fennec_texts.known
let () = tell ()

let embed ~written_in:source several =
  written_in := source;
  files := List.map (fun (lang, form, packed) -> { lang; form; packed; texts = Atomic.make None; names = Atomic.make None }) several;
  tell ()

let alternates ?origin conn =
  if not (several ()) then []
  else
    let start = Option.value origin ~default:(Conn.scheme conn ^ "://" ^ Option.value (Conn.req_header conn "host") ~default:(Conn.host conn)) in
    List.filter_map (fun lang -> Option.map (fun path -> (lang, start ^ path)) (in_language conn lang)) (all ())

let without_lang conn =
  let rest = List.filter (fun part -> part <> "lang" && not (String.starts_with ~prefix:"lang=" part)) (String.split_on_char '&' (Conn.query_string conn)) in
  match List.filter (( <> ) "") rest with [] -> "" | rest -> "?" ^ String.concat "&" rest

let query_of conn = match Conn.query_string conn with "" -> "" | query -> "?" ^ query

let one_address ~moved conn =
  let path = Conn.path conn in
  let address = written path in
  if address == path || Conn.answered conn || Paw.Path.plain (Conn.raw_path conn) = address || Option.fold (Conn.route conn) ~none:false ~some:moved then conn
  else Conn.halt (Conn.redirect conn ~status:(match Conn.meth conn with GET | HEAD -> 301 | _ -> 308) (address ^ query_of conn))

let slashes = String.fold_left (fun n c -> if c = '/' then n + 1 else n) 0

(* as Paw.Normalize_path, in one step *)
let one_form conn =
  let path = Conn.path conn and raw = Conn.raw_path conn in
  if raw == path || slashes raw <= slashes path then conn else Conn.redirect ~status:308 conn (written path ^ query_of conn)

let keep conn =
  match Conn.query conn "lang" with
  | Some lang when Conn.meth conn = GET && several () && is_one lang && Conn.req_header conn "upgrade" = None && not (Conn.answered conn) ->
    let conn = Conn.set_cookie conn cookie lang ~max_age:(365 * 24 * 3600) in
    Conn.halt (Conn.redirect ~status:303 conn (Option.value (in_language conn lang) ~default:(Conn.raw_path conn) ^ without_lang conn))
  | _ -> conn

let to_its_language pattern conn =
  let lang = of_the_visitor conn in
  let swap name = if name = ":lang" then lang else name in
  let query = match Conn.query_string conn with "" -> "" | query -> "?" ^ query in
  Conn.redirect conn (String.concat "/" (List.map swap (String.split_on_char '/' pattern)) ^ query)

let%fixture pack texts = String.concat "\000" (List.map (fun (key, forms) -> key ^ "\001" ^ String.concat "\002" forms) texts)

let%fixture translated f =
  let before = (!written_in, !files) in
  let one_or_many n = if n = 1 then 0 else 1 in
  embed ~written_in:"en" [ ("de", one_or_many, pack [ ("Cart", [ "Korb" ]); ("{n} item", [ "ein Ding"; "{n} Dinge" ]) ]); ("pt-BR", one_or_many, pack [ ("Cart", [ "Carrinho" ]) ]) ];
  Fun.protect f ~finally:(fun () -> written_in := fst before; files := snd before; tell ())

let%fixture conn ?(headers = []) ?(query = "") ?route ?(params = []) path =
  let conn = Conn.make (Paw.Http.make_request ~meth:GET ~path ~query_string:query ~host:"shop.example" ~headers:(("host", "shop.example") :: headers) ()) in
  Option.iter (Conn.set_route conn) route;
  Conn.set_path_params conn params

let%fixture reads conn = Conn.with_current conn (fun () -> Fennec_texts.say "Cart")

let%test "the address says the language, then the app, then what was kept, then the browser" =
  translated @@ fun () ->
  let browser = [ ("accept-language", "fr, pt;q=0.9, de;q=0.8") ] and kept = [ ("cookie", "lang=de") ] in
  let of_german_app c = of_app c (fun () -> Some "de"); c in
  reads (conn "/") = "Cart" && reads (conn ~headers:browser "/") = "Carrinho" && reads (conn ~headers:(kept @ browser) "/") = "Korb"
  && reads (of_german_app (conn ~headers:browser "/")) = "Korb"
  && reads (of_german_app (conn ~headers:kept ~params:[ ("lang", "en") ] "/en")) = "Cart"
  && reads (conn ~headers:[ ("cookie", "lang=xx") ] "/") = "Cart"

let%test "what a browser asks for: the best first, and a country is happy with the language" =
  translated @@ fun () ->
  List.map asked_for [ "de-AT,de;q=0.9,en;q=0.8"; "en;q=0.1, PT-br"; "fr"; "de;q=0, en"; ""; ";;,q=" ] = [ Some "de"; Some "pt-BR"; None; Some "en"; None; None ]

let%test "a mail to somebody else is in their language, and a number has its form" =
  translated @@ fun () ->
  Conn.with_current (conn "/") (fun () -> during "de" (fun () -> [ Fennec_texts.say "Cart"; Fennec_texts.count "{n} item" "{n} items" 1; Fennec_texts.count "{n} item" "{n} items" 2 ]))
  = [ "Korb"; "ein Ding"; "{n} Dinge" ]

let%test_unit "a link to ?lang=de keeps it, and leads to the same page" =
  translated @@ fun () ->
  let answer conn = match Conn.resp (keep conn) with Some { status = 303; headers; _ } -> (Option.get (Paw.Headers.get headers "location"), Option.value (Paw.Headers.get headers "set-cookie") ~default:"") | _ -> ("", "") in
  let to_, kept = answer (conn ~query:"page=2&lang=de" "/products") in
  Hunt_unit.check "the rest of the query stays" (to_ = "/products?page=2");
  Hunt_unit.check "for a year" (Hunt_unit.contains kept "lang=de" && Hunt_unit.contains kept "31536000");
  Hunt_unit.check "where the address has it, there" (fst (answer (conn ~query:"lang=de" ~route:"/s/:lang/about" ~params:[ ("lang", "en") ] "/s/en/about")) = "/s/de/about");
  Hunt_unit.check "one that there is not" (answer (conn ~query:"lang=xx" "/") = ("", ""))

let%test "an address without a language leads to the one of the visitor, and one with another word is no page" =
  translated @@ fun () ->
  (match Conn.resp (to_its_language "/s/:lang" (conn ~query:"a=1" ~headers:[ ("accept-language", "de") ] "/s")) with
  | Some answer -> Paw.Headers.get answer.headers "location" = Some "/s/de?a=1"
  | None -> false)
  && is_there (conn ~params:[ ("lang", "de") ] "/de") && not (is_there (conn ~params:[ ("lang", "xx") ] "/xx"))

let%test "what is not there is told in the language of its address, if one stands where the pages have theirs" =
  translated @@ fun () ->
  let before = !below in
  Fun.protect ~finally:(fun () -> below := before) @@ fun () ->
  let browser = [ ("accept-language", "pt") ] in
  below := [ "/s" ];
  List.map (fun path -> reads (conn ~headers:browser path)) [ "/s/de/nothing"; "/s/de"; "/de/nothing"; "/s/xx/nothing"; "/s" ] = [ "Korb"; "Korb"; "Carrinho"; "Carrinho"; "Carrinho" ]

let%test "a page has an address in each language" =
  translated @@ fun () ->
  alternates (conn ~route:"/:lang/about" ~params:[ ("lang", "de") ] "/de/about")
  = [ ("en", "http://shop.example/en/about"); ("de", "http://shop.example/de/about"); ("pt-BR", "http://shop.example/pt-BR/about") ]
  && List.hd (alternates ~origin:"https://shop.de" (conn ~route:"/:lang/about" ~params:[ ("lang", "de") ] "/de/about")) = ("en", "https://shop.de/en/about")
  && alternates (conn ~route:"/about" "/about") = []

let%test "a page that differs by its visitor says so to whoever keeps it, and one that does not says nothing" =
  let vary conn = ignore (reads conn); Paw.Headers.get (Conn.apply_before_send conn (Paw.Http.text "")).headers "vary" in
  vary (conn "/") = None && translated @@ fun () -> vary (conn "/") = Some "Accept-Language, Cookie" && vary (conn ~params:[ ("lang", "de") ] "/de") = None
