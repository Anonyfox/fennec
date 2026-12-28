type names = { said : string -> string option; meant : string -> string option }

let context = "address"

let pair ~encode (name, said) =
  let said = encode said in
  match String.index_opt name '/' with
  | None -> let name = encode name in ((name, said), (said, name))
  | Some i ->
    let before = encode (String.sub name 0 i) and name = encode (String.sub name (i + 1) (String.length name - i - 1)) in
    ((before ^ "/" ^ name, said), (before ^ "/" ^ said, name))

(* what stands before a part is known by its name in the code, in both directions *)
let rec along find next before = function
  | [] -> []
  | part :: rest ->
    let other = match find (before ^ "/" ^ part) with Some _ as found -> found | None -> find part in
    let other = Option.value other ~default:part in
    other :: along find next (next part other) rest

let change direction ~below names path =
  let behind part =
    let from = String.length part + 1 in
    if not (String.starts_with ~prefix:(part ^ "/") path) then None
    else
      match String.split_on_char '/' (String.sub path from (String.length path - from)) with
      | lang :: (_ :: _ as rest) -> Option.map (fun names -> String.concat "/" (part :: lang :: direction names rest)) (names lang)
      | _ -> None
  in
  Option.value (List.find_map behind below) ~default:path

let write = change (fun names -> along names.said (fun part _ -> part) "")
let read = change (fun names -> along names.meant (fun _ other -> other) "")

let%fixture of_entries entries =
  let to_, from = List.split (List.map (pair ~encode:(function "über" -> "%C3%BCber" | name -> name)) entries) in
  { said = (fun name -> List.assoc_opt name to_); meant = (fun name -> List.assoc_opt name from) }

let%test "the page of the code and the address of a language, there and back" =
  let german = of_entries [ ("zodiac", "sternzeichen"); ("aries", "widder"); ("about", "über"); ("moon", "der-mond"); ("planets", "planeten"); ("planets/moon", "mond") ] in
  let names = function "de" -> Some german | _ -> None in
  let both (code, address) = write ~below:[ ""; "/s" ] names code = address && read ~below:[ ""; "/s" ] names address = code in
  List.for_all both
    [ ("/de/zodiac/aries", "/de/sternzeichen/widder"); ("/de/planets/moon", "/de/planeten/mond"); ("/de/tarot/moon", "/de/tarot/der-mond"); ("/de/about", "/de/%C3%BCber"); ("/s/de/zodiac/x", "/s/de/sternzeichen/x");
      ("/en/zodiac/aries", "/en/zodiac/aries"); ("/x/de/zodiac", "/x/de/zodiac"); ("/de", "/de"); ("/", "/"); ("/s", "/s") ]
  && read ~below:[ "" ] names "/de/zodiac/widder" = "/de/zodiac/aries"

let before lang path =
  let rec go = function [] -> None | part :: _ when part = lang -> Some [] | part :: rest -> Option.map (List.cons part) (go rest) in
  match String.split_on_char '/' path with "" :: rest -> Option.map (fun parts -> String.concat "/" (match parts with [] -> [] | parts -> "" :: parts)) (go rest) | _ -> None

let in_another ~below lang other path =
  let behind = String.length below + 1 + String.length lang in
  below ^ "/" ^ other ^ String.sub path behind (String.length path - behind)

let%test "a page knows by its path where its language stands, and what it is in another" =
  List.map (before "de") [ "/de"; "/de/about"; "/shop/x/de/about"; "/about/dens"; "/" ] = [ Some ""; Some ""; Some "/shop/x"; None; None ]
  && in_another ~below:"" "de" "pt-BR" "/de/about" = "/pt-BR/about" && in_another ~below:"/s" "de" "en" "/s/de" = "/s/en"
