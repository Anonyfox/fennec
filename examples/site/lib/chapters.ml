(* The guide, by the tail of its address. It could come from a CMS or a folder of texts as well. *)
type t = { title : string; text : string }

let all =
  [ ("start", { title = "Getting started"; text = "Run fennec dev and edit any page." });
    ("routing/files", { title = "File routes"; text = "A file is a route; a folder is a path segment." });
    ("routing/catalogs", { title = "Catalog routes"; text = "A nested catch-all serves a whole data-driven page space." }) ]

let find tail = List.assoc_opt tail all

let that_say word =
  let word = String.lowercase_ascii (String.trim word) in
  let says text =
    let text = String.lowercase_ascii text in
    let n = String.length word in
    let rec at i = i + n <= String.length text && (String.sub text i n = word || at (i + 1)) in
    at 0
  in
  List.filter (fun (_, chapter) -> says chapter.title || says chapter.text) all

let%test "a word is looked for in titles and texts, and no word is in all of them" =
  List.map fst (that_say " ROUTE") = [ "routing/files"; "routing/catalogs" ] && that_say "" = all && that_say "badger" = []
