let goes_to file =
  let without ending = Filename.chop_suffix_opt ~suffix:ending file in
  (* the script of the app ends in .js as well, and its stylesheet as the sheet does that it is made of *)
  match (without ".sheet.css", without ".vendor.js", without ".texts.js", without ".bc.js", without ".css") with
  | Some _, _, _, _, _ -> None
  | _, Some name, _, _, _ -> Some (Filename.concat name "vendor.js")
  | _, _, Some said, _, _ ->
    let lang = Filename.extension said in
    if lang = "" then None else Some (Filename.concat (Filename.chop_suffix said lang) (String.sub lang 1 (String.length lang - 1) ^ ".js"))
  | _, _, _, Some name, _ -> Some (Filename.concat name "main.js")
  | _, _, _, _, Some name -> Some (Filename.concat name "main.css")
  | _ -> None

let%test "each has its place" =
  List.map goes_to [ "shop.bc.js"; "shop.css"; "shop.vendor.js"; "shop.de.texts.js"; "shop.sheet.css"; "shop.ml"; "shop.texts.js" ]
  = [ Some "shop/main.js"; Some "shop/main.css"; Some "shop/vendor.js"; Some "shop/de.js"; None; None; None ]
