open Fennec_loop

let has part text =
  let n = String.length part in
  let rec from i = i + n <= String.length text && (String.sub text i n = part || from (i + 1)) in
  from 0

(* The data that a component gets from the server is written in it, and the browser's part of it does not show when that changes. A page with a [load] is
   not asked about: it has no data when it is started again, says so and is loaded. *)
let fits ~read ~saved (answers : Served.answer list) =
  match answers with
  | [ { sources; files = []; wrong = []; _ } ] ->
    let is_drawn file = Filename.extension file = ".css" || (Filename.extension file = ".mlx" && List.mem file sources && not (has "Server_only" (read file))) in
    List.for_all is_drawn saved
  | _ -> false

let json_string text =
  let out = Buffer.create (String.length text + 20) in
  Buffer.add_char out '"';
  String.iter
    (function
      | ('"' | '\\') as char -> Buffer.add_char out '\\'; Buffer.add_char out char
      | '\n' -> Buffer.add_string out "\\n"
      | char when char < ' ' -> Buffer.add_string out (Printf.sprintf "\\u%04x" (Char.code char))
      | char -> Buffer.add_char out char)
    text;
  Buffer.add_char out '"';
  Buffer.contents out

let patch ~from ~into ~styles (answer : Served.answer) =
  let list texts = "[" ^ String.concat "," (List.map json_string texts) ^ "]" and or_null some = Option.fold ~none:"null" ~some in
  let script (name, texts) = json_string name ^ ":" ^ or_null list texts in
  Printf.sprintf {|{"from":%s,"to":%s,"scripts":{%s},"styles":%s,"sheets":%b}|} (json_string from) (json_string into) (String.concat "," (List.map script answer.scripts)) (or_null json_string styles)
    (answer.sheets <> [])

let styles text =
  let after mark from = let n = String.length mark in let rec go i = if i + n > String.length text then None else if String.sub text i n = mark then Some i else go (i + 1) in go from in
  let opening = "{furcss|" in
  Option.bind (after opening 0) @@ fun start ->
  let start = start + String.length opening in
  Option.map (fun stop -> String.sub text start (stop - start)) (after "|furcss}" start)

let%fixture answer = { Served.sources = [ "web/components/card.mlx" ]; scripts = [ ("shop", Some [ "//# shape: Card:[]\n\"a\"" ]); ("admin", None) ]; sheets = []; files = []; wrong = []; ms = 1. }

let%test "a page takes over what it draws itself, and nothing else" =
  let fits ?(text = "let make () = <p>\"Hi\"</p>") saved answers = fits ~read:(Fun.const text) ~saved answers in
  let card = "web/components/card.mlx" in
  fits [ card ] [ answer ]
  && fits [ card; "web/theme.css" ] [ answer ]
  && not (List.mem true
       [ fits [ card; "workflows/pay.ml" ] [ answer ]; (* the server knows something else, too *)
         fits [ card; "web/components/title.mlx" ] [ answer ]; (* only what the server makes of that one is new *)
         fits ~text:"let make () = Data.local \"me\" (Server_only.fn who)" [ card ] [ answer ];
         fits [ card ] [ { answer with files = [ "logo.svg" ] } ];
         fits [ card ] [ answer; answer ]; (* nobody was told of the first *)
         fits [ card ] [] ])

let%test_unit "what it is told" =
  Hunt_unit.check_eq ~show:Fun.id "the patch"
    ~expected:{|{"from":"1","to":"2","scripts":{"shop":["//# shape: Card:[]\n\"a\""],"admin":null},"styles":".a{content:\"\u0001\"}","sheets":false}|}
    ~got:(patch ~from:"1" ~into:"2" ~styles:(Some ".a{content:\"\001\"}") answer)

let%test "the styles are taken out of their module" = styles "(* The styles. *)\nlet css = {furcss|.a { b: c }|furcss}\n" = Some ".a { b: c }" && styles "let css = \"\"" = None
