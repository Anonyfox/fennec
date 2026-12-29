let folder i = Printf.sprintf "part%d/area%d" (i / 20) i
let app ~apps i = Printf.sprintf "app%d" (i mod apps)
let page ~apps i = Printf.sprintf "/%s/area%d" (app ~apps i) i

(* the texts have the number of their area where {i} stands, and {j}, {k}, {m} what goes with it *)
let fill what text = List.fold_left (fun text (find, repl) -> Fennec_dev.Scaffold.subst ~find:("{" ^ find ^ "}") ~repl text) text what

let collection =
  {|(* what area {i} keeps *)
type stage = Open{i} | Won{i} | Lost{i} [@@deriving model]

type t = {
  id : string;
  owner : string;
  title : string; [@trim] [@non_empty "It needs a title"] [@max_len (80, "Keep it short")]
  stage : stage;
  value : int; [@min (0, "Not less than nothing")]
  note : string;
  touched_at : float;
  created_at : float;
}
[@@deriving collection ~name:"items{i}"]

let () = [%index owner; stage]
let is_open d = match d.stage with Open{i} -> true | Won{i} | Lost{i} -> false
let label d = d.title ^ " (" ^ string_of_int d.value ^ ")"

let%test "what is won is no longer open" = not (is_open { id = ""; owner = ""; title = "x"; stage = Won{i}; value = 1; note = ""; touched_at = 0.; created_at = 0. })
|}

let rule =
  {|
(* what the {k}. rule of this part of the business says about an amount: {m} is its weight *)
type outcome_{k} = Kept_{k} of int | Refused_{k} of string | Later_{k} of { due : int; why : string }

let judge_{k} ~limit amount =
  if amount < 0 then Refused_{k} "less than nothing"
  else if amount > limit * {m} then Later_{k} { due = amount - limit; why = Printf.sprintf "%d over the limit" (amount - limit) }
  else Kept_{k} (amount * {m} / 100)

let total_{k} ~limit amounts =
  List.fold_left (fun sum a -> match judge_{k} ~limit a with Kept_{k} n -> sum + n | Refused_{k} _ -> sum | Later_{k} l -> sum + l.due) 0 amounts

let words_{k} = function
  | Kept_{k} n -> "kept " ^ string_of_int n
  | Refused_{k} why -> "refused: " ^ why
  | Later_{k} { due; why } -> Printf.sprintf "later (%d): %s" due why
|}

let workflow i j =
  let before =
    if j > 0 then Printf.sprintf "let before ~limit xs = Flow%d_%d.total_0 ~limit xs" i (j - 1)
    else if i mod 20 > 0 then Printf.sprintf "let before ~limit xs = Flow%d_3.total_0 ~limit xs" (i - 1)
    else "let before ~limit xs = limit + List.length xs"
  in
  fill [ ("i", string_of_int i); ("j", string_of_int j) ] "(* part {j} of area {i} *)\nlet worth (d : Item{i}.t) = if Item{i}.is_open d then d.value else 0\n"
  ^ before ^ "\n"
  ^ String.concat "" (List.init 4 (fun k -> fill [ ("k", string_of_int k); ("m", string_of_int (k + 2 + j)) ] rule))
  ^ {|
let%test "nothing is worth nothing" = total_0 ~limit:10 [] = 0
let%test "less than nothing is refused" = judge_1 ~limit:10 (-1) = Refused_1 "less than nothing"
let%test "in words" = words_2 (Kept_2 3) = "kept 3"
|}

let component =
  {|(* card {j} of area {i} *)
[%%style {scss|
.card{i}-{j} { display: grid; gap: 1rem; padding: 1.5rem; border: 1px solid var(--brand); &:hover { background: var(--brand); } }
.card{i}-{j}-title { font-size: 1.{j}rem; font-weight: 600; }
|scss}]

let size amount = if amount > 100 then "large" else if amount > 10 then "middling" else "small"

let make ~(title : string) ~(amount : int) () =
  let count = signal 0 in
  let shut = signal false in
{live}  <section class="card{i}-{j}">
    <h3 class="card{i}-{j}-title">{title}</h3>
    <button onClick={count := !count - 1}>less</button>
    <span>{string_of_int (!count + amount)}</span>
    <button onClick={count := !count + 1}>more</button>
    <button onClick={shut := not !shut}>{if !shut then "open" else "shut"}</button>
    <em>{size amount}</em>
    {inner}
  </section>

let%test "three is not much" = size 3 = "small"
|}

let card i j =
  let live, inner =
    if j = 0 then
      ( fill [ ("i", string_of_int i) ] "  let rows = Items_of{i}.live () in\n",
        fill [ ("i", string_of_int i) ] {|<ul>{each !rows (fun (d : Item{i}.t) -> <li key=(d.id) onClick={ignore (Touch{i}.call ~id:d.id)}>{Item{i}.label d}</li>)}</ul>|} )
    else ("", Printf.sprintf {|<Card%d_%d title="within" amount=(amount + 1) />|} i (j - 1))
  in
  fill [ ("live", live); ("inner", inner); ("i", string_of_int i); ("j", string_of_int j) ] component

let publication = "(* what is open in area {i} *)\nlet access = public\nlet query () = Item{i}.query ~where:Item{i}.([%q value > 0]) ~sort:Item{i}.([%sort at desc]) ()\n" |> Fennec_dev.Scaffold.subst ~find:"%sort at" ~repl:"%sort touched_at"

let meth =
  {|(* somebody has looked at one *)
let access = public
let call ~id:(one : string) () : bool = match Item{i}.(find_one [%q id = one]) with Some d -> ignore (Item{i}.save { d with touched_at = now () }); true | None -> false
|}

let page_mlx =
  {|let () = Head.title "Area {i}"

let view =
  <section class="page">
    <h1>Area {i}</h1>
    <Card{i}_2 title="All of it" amount=(3) />
    <Card{i}_1 title="And some" amount=(30) />
    <a href=(Paths.{App}.area{i}_new ())>one more</a>
  </section>
|}

let form_mlx =
  {|(* one more in area {i} *)
type t = {
  title : string; [@trim] [@non_empty "It needs a title"] [@max_len (80, "Keep it short")]
  value : int; [@min (0, "Not less than nothing")]
}
[@@deriving model]

let view () (f : Form.ctx) =
  <form method="post">
    <h1>One more in area {i}</h1>
    <input name="title" attrs=(Form.input_attrs Fields.title) value=(Form.value f "title") />
    {Form.error f "title"}
    <input name="value" attrs=(Form.input_attrs Fields.value) value=(Form.value f "value") />
    {Form.error f "value"}
    <button>Keep it</button>
  </form>

let submit () (t : t) =
  let now = now () in
  let limit = Flow{i}_3.before ~limit:10 [ t.value ] in
  ignore (Item{i}.create { Item{i}.id = ""; owner = ""; title = t.title; stage = Item{i}.Open{i}; value = t.value + (limit * 0); note = ""; touched_at = now; created_at = now });
  redirect (Paths.{App}.area{i} ())
|}

let layout =
  {|let access = public
let base = "/{app}"

let view =
  <main class="{app}">
    {outlet ()}
  </main>
|}

let of_area ~apps i =
  let app = app ~apps i and at = folder i in
  let fill = fill [ ("i", string_of_int i); ("App", String.capitalize_ascii app); ("app", app) ] in
  let named fmt = Printf.sprintf fmt at i in
  [ (named "collections/%s/item%d.ml", fill collection); (named "web/publications/%s/items_of%d.ml", fill publication); (named "web/methods/%s/touch%d.ml", fill meth);
    (Printf.sprintf "web/apps/%s/area%d/index.mlx" app i, fill page_mlx); (Printf.sprintf "web/apps/%s/area%d/new.mlx" app i, fill form_mlx) ]
  @ List.init 4 (fun j -> (Printf.sprintf "workflows/%s/flow%d_%d.ml" at i j, workflow i j))
  @ List.init 3 (fun j -> (Printf.sprintf "web/components/%s/card%d_%d.mlx" at i j, card i j))

let of_app name =
  [ (Printf.sprintf "web/apps/%s/layout.mlx" name, fill [ ("app", name) ] layout);
    (Printf.sprintf "web/apps/%s/index.mlx" name, Printf.sprintf "let view = <h1>%s</h1>\n" name);
    (Printf.sprintf "web/apps/%s/style.css" name, Printf.sprintf ".%s {\n  max-width: 60rem;\n}\n" name) ]

(* What stands on pages without a script: an island, what it shows and could show, and a component that reads on the server. *)
let islands =
  let part name = (Printf.sprintf "web/components/islands/%s.mlx" name, Printf.sprintf "let make () = <b>%s</b>\n" name) in
  [ ("web/components/islands/dial.mlx", "let make () =\n  let n = signal 1 in\n  <p><button onClick={n := !n + 1}>{string_of_int !n}</button><Needle /></p>\n\nlet island = Island.plain __FILE__ make\n");
    part "needle"; part "scale"; ("web/components/islands/worth.mlx", "let make () = <p>{string_of_int (Flow0_3.total_0 ~limit:10 [ 1; 2 ])}</p>\n");
    ("web/apps/app0/dials.mlx", "type t = { turn : int } [@@deriving model]\nlet view () (_ : Form.ctx) = <form method=\"post\"><Dial.island /><Worth /></form>\nlet submit () (_ : t) = redirect \"/\"\n") ]

let files ~areas ~apps =
  let apps = min areas apps in
  let names = List.init apps (Printf.sprintf "app%d") in
  let server = Printf.sprintf "let () = Fennec.serve [ Fennec.endpoint \"all\" [ %s ] ]\n" (String.concat "; " (List.map (( ^ ) "Routes.") names)) in
  let common = [ "dune-project"; "dune-workspace"; "dune"; Fennec_dev.App_dune.path; "web/theme.css"; "public/robots.txt" ] in
  List.filter (fun (file, _) -> List.mem file common) (Fennec_dev.New_app.files ~name:"scale")
  @ (("server.ml", server) :: ("private/texts/terms.md", "# Terms\n") :: List.concat_map of_app names)
  @ islands
  @ List.concat (List.init areas (of_area ~apps))

let%test "twelve modules for each area, and an app with all it needs [budget 200ms: writes 500 files in memory]" =
  let count = List.length (files ~areas:40 ~apps:3) in
  count = (40 * 12) + (3 * 3) + 8 + List.length islands && not (List.exists (fun (_, text) -> Hunt_unit.contains text "{i}" || Hunt_unit.contains text "{App}") (files ~areas:2 ~apps:2))
