(* where [part] stands in the source, against where the text that is parsed says so *)
let find s part =
  let n = String.length part in
  let rec go i = if String.sub s i n = part then i else go (i + 1) in
  go 0

let place source at =
  let before = String.split_on_char '\n' (String.sub source 0 at) in
  let column = String.length (List.nth before (List.length before - 1)) in
  { Lexing.pos_fname = "x.mlx"; pos_lnum = List.length before; pos_bol = at - column; pos_cnum = at }

let there_and_back source part =
  let text, positions = Fur_mlx.Surface.read source in
  let source = place source (find source part) and text = place text (find text part) in
  Fur_mlx.Positions.in_source positions text = source && (Fur_mlx.Positions.as_read positions source).pos_cnum = text.pos_cnum

let%test "what stands behind text, a renamed attribute or a fragment is told of its own place" =
  there_and_back "let v = <div>todos: {List.length xs} of {all}</div>" "List.length"
  && there_and_back "let v = <div>todos: {List.length xs} of {all}</div>" "all"
  && there_and_back {|let v = <p class="a" id=(name)>x</p>|} "name"
  && there_and_back "let v = <><b>{x}</b>{name}</>" "name"

let%test "text of several lines moves neither the lines nor the columns behind it" =
  there_and_back "let v =\n  <p>\n    several\n    lines\n  </p>\nlet after = 1" "after"

let%test "a file without any of it has no place to tell" =
  Fur_mlx.Positions.is_unchanged (snd (Fur_mlx.Surface.read "let f a = a < 1 (* <p> *)"))

let mistake source =
  match Fur_mlx.parse ~file:"card.mlx" source with
  | Ok _ -> None
  | Error report ->
    let start = report.main.loc.loc_start in
    Some (start.pos_fname, start.pos_lnum, start.pos_cnum - start.pos_bol)

let%test "a mistake is told of the file and the place where it is written" =
  mistake "let v = <p>hello world {1 + 2}</p>" = None
  && mistake "let a = 1\nlet v = <p>oops here {1 + }</p>" = Some ("card.mlx", 2, 26)

let%prop "any text at all is read to its end, and its places are in the order of the source" = fun (pieces : int list) ->
  let words = [| "<"; ">"; "/"; "{"; "}"; "("; ")"; "(*"; "*)"; "\""; "'"; "\\"; "|"; "{|"; "|}"; "p"; "class"; "="; " "; "\n"; "<p>"; "</p>"; "<>"; "</>" |] in
  let source = String.concat "" (List.map (fun i -> words.((i land 0xffff) mod Array.length words)) pieces) in
  let text, positions = Fur_mlx.Surface.read source in
  let told = List.init (String.length text + 1) (fun at -> (Fur_mlx.Positions.in_source positions { Lexing.dummy_pos with pos_cnum = at }).pos_cnum) in
  List.sort compare told = told && List.for_all (fun at -> 0 <= at && at <= String.length source) told
