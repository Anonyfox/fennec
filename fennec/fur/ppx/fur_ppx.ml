(* All that a file of an app needs: what fur.ppx does, the kinds of files that Fennec adds to it, queries and
   [[@@deriving collection]]. *)

open Ppxlib
open Fur_ppx_rules
open Fennec_layout

let for_the_browser = ref false
let handlers = ref false
let in_an_app = ref false
let methods = ref false
let template = ref ""
let styles = ref ""

let () =
  Driver.add_arg "-app" (Stdlib.Arg.Set in_an_app) ~doc:"the files are those of an app, and what each is stands in its folder";
  Driver.add_arg "-browser" (Stdlib.Arg.Set for_the_browser) ~doc:"make the browser's copy of a file: without its tests, its parts for the server and what only they use";
  Driver.add_arg "-handler" (Stdlib.Arg.Set handlers) ~doc:"the files are those of web/handlers/";
  Driver.add_arg "-handler-template" (Stdlib.Arg.Set_string template) ~doc:"PATH the document around every page, unless its file has a [let template]";
  Driver.add_arg "-handler-styles" (Stdlib.Arg.Set_string styles) ~doc:"PATH the styles in it, unless its file has a [let styles]";
  Driver.add_arg "-method" (Stdlib.Arg.Set methods) ~doc:"the files are those of web/methods/"

let parts = [ Method_file.by_hand ]

let is_test item =
  match item.pstr_desc with
  | Pstr_extension (({ txt = "test" | "test_unit" | "prop" | "golden" | "fixture"; _ }, _), _) -> true
  | _ -> false

type file = Method | Helper | Handler of Chrome.t | Form of Chrome.t | Component

let lower_file ~browser kind str =
  let str = if browser then List.filter (fun item -> not (is_test item)) str else str in
  let leave_out ~always str = if browser then For_the_server.leave_out ~parts ~always ~others:`Leaves str else str in
  let file ~signals lower_file =
    let scope, str = Style.take str in
    lower ~scope ~signals (lower_file str)
  in
  match kind with
  (* it is the server's OCaml, where [!] reads a ref *)
  | Method -> file ~signals:false (fun str -> leave_out ~always:[ Tree.name_of_file str ] (Method_file.lower str))
  | Helper -> file ~signals:false (leave_out ~always:[ Tree.name_of_file str ])
  | Handler chrome -> file ~signals:true (fun str -> leave_out ~always:[ "boot" ] (Handler_file.lower ~browser ~chrome str))
  | Form chrome -> file ~signals:true (Form_file.lower ~browser ~chrome)
  | Component -> component ?for_the_browser:(if browser then Some parts else None) str

let has name str = List.exists (Tree.defines name) str
let open_names = Fennec_pulse_sift_ppx_rules.App_names.open_

(* a file of an app, which is what its folder says *)
let file_of_app str =
  match str with
  | [] -> []
  | first :: _ ->
    let loc = { first.pstr_loc with loc_end = first.pstr_loc.loc_start } in
    let told = function Ok it -> it | Error why -> Location.raise_errorf ~loc "fennec: %s" why in
    let folder, path = App.locate ~loc (Tree.file str) in
    let facts = App.facts folder in
    let browser = facts.side = In_the_browser in
    let markup = Filename.check_suffix (Tree.file str) ".mlx" in
    (match told (Place.of_path path) with
    | Made -> str
    | Server -> open_names (lower_file ~browser:false Component str)
    | On_the_server | Email when browser -> []
    | On_the_server | Shared -> open_names (lower_file ~browser Component str)
    | Email | Component -> App.open_fur (open_names (lower_file ~browser Component str))
    | Method when markup -> App.open_fur (open_names (lower_file ~browser Method str))
    | Method -> if browser then [] else App.open_fur (open_names str)
    | Page { app; file } ->
      let page = app ^ "/" ^ file in
      if markup && not (has "view" str || has "make" str) then
        told (Error (if Filename.basename file = "layout.mlx" then "a layout says what stands around its pages: let view = <main>{outlet ()}</main>" else "a page says what it shows: let view = <main>…</main>"));
      if markup then told (Facts.agree facts ~page ~loads:(has "load" str) ~submits:(has "submit" str));
      (* a page with a [load] is live also in an app that is not *)
      if browser && ((List.mem app facts.static && not (List.mem page facts.loaded)) || not markup) then []
      else if not markup then
        let at = List.filter_map (function Fur_tools.Routes.Literal _ -> None | Param part | Rest part -> Some part) (Model.address app file).segments in
        open_names (Address_file.lower ~at (App.uncover facts str))
      else
        let chrome = { Chrome.template = "Frames." ^ app; styles = "Styles.css"; script = "/_apps/" ^ Model.name app file ^ "/main.js" } in
        let kind = if List.mem page facts.loaded then Handler chrome else if List.mem page facts.submitted then Form chrome else Component in
        let str = if file = "layout.mlx" then App.settings str else str in
        App.open_fur (App.open_names (App.uncover facts (lower_file ~browser kind str))))

let impl str =
  let browser = !for_the_browser in
  if !in_an_app then file_of_app str
  else
    let chrome = { Chrome.none with template = !template; styles = !styles } in
    let kind =
      if !methods then if Filename.check_suffix (Tree.file str) ".mlx" then Method else Helper
      else if !handlers && has "load" str then Handler chrome
      else if !handlers && has "submit" str then Form chrome
      else Component
    in
    open_names (lower_file ~browser kind str)

let intf signature =
  if !in_an_app then App.interface signature else Fennec_pulse_sift_ppx_rules.App_names.open_intf signature

let _ = Collection_deriver.deriver

let () = Driver.register_transformation "fennec" ~impl ~intf ~rules:Burrow_ppx_rules.Queries.rules

(* a file of web/ as it is left for one of the two sides *)
type%fixture side_of = A_method | A_handler

let%fixture side ~browser kind path text =
  methods := kind = A_method;
  handlers := kind = A_handler;
  for_the_browser := browser;
  let source = Lexing.from_string text in
  Lexing.set_filename source path;
  match Pprintast.string_of_structure (Driver.map_structure (Parse.implementation source)) with
  | text -> text
  | exception exn -> ( match Location.Error.of_exn exn with Some e -> "Error: " ^ Location.Error.message e | None -> raise exn)

let%fixture in_the_browser kind = side ~browser:true kind
let%fixture on_the_server kind = side ~browser:false kind
let%fixture is_refused text = List.exists (fun prefix -> String.starts_with ~prefix text) [ "Error: fennec: "; "Error: fur: " ]

let%fixture both text = [ on_the_server A_method "web/methods/add_note.mlx" text; in_the_browser A_method "web/methods/add_note.mlx" text ]
let%fixture is_told_of_a_method ~that text = List.for_all (fun told -> is_refused told && Hunt_unit.contains told that) (both text)
let%fixture is_fine text = List.for_all (fun compiled -> not (is_refused compiled)) (both text)
let%fixture by_hand = {|Pulse.method_ "add_note" ~args:(Sift.a1 Sift.string) ~result:Sift.unit ~server:(fun _ text -> Note.add text) ()|}

let%test "a typed function and a call of Pulse.method_ are methods" =
  is_fine "let add_note (text : string) : unit = Note.add text"
  && is_fine ("let add_note = " ^ by_hand)
  && is_fine ("let add_note : (string, unit) Method.t = (" ^ by_hand ^ ")")

let%test "a method that does not say what it returns is told, with the way to write it" =
  List.for_all
    (is_told_of_a_method ~that:"annotate what this method returns — the wire contract is derived from the signature, as in `let add_note (text : string)")
    [ "let add_note (text : string) = Note.add text"; "let add_note text = Note.add text"; "let add_note = function text -> Note.add text" ]

let%test "a file without the method of its name is told" =
  List.for_all
    (is_told_of_a_method ~that:"a file of web/methods/ has the method of its name")
    [ "let addnote (text : string) : unit = Note.add text"; "let longest = 500"; "module M = struct let add_note (text : string) : unit = () end" ]

let%test "anything else under its name is told, since nobody knows which part of it is the server's" =
  List.for_all
    (is_told_of_a_method ~that:"a method is written as a function")
    [ "let add_note = Helpers.declare handler"; "let add_note = let n = ref 0 in fun (text : string) : unit -> incr n"; "let add_note = M.add_note" ]

let%test "a method stands by itself, and there is one" =
  is_told_of_a_method ~that:"without `rec` and `and`" "let rec add_note (text : string) : unit = add_note text"
  && is_told_of_a_method ~that:"without `rec` and `and`" "let add_note (text : string) : unit = () and other = 1"
  && is_told_of_a_method ~that:"this is a second `add_note`" "let add_note (text : string) : unit = () let add_note (text : string) : unit = ()"

let%test "a guard, a guess or a limit that nothing would run is told" =
  let authorize = "let%authorize add_note text = ignore (Pulse.signed_in ())\n" in
  is_fine (authorize ^ "let add_note (text : string) : unit = Note.add text")
  && is_told_of_a_method ~that:"put it into ~server" (authorize ^ "let add_note = " ^ by_hand)
  && is_told_of_a_method ~that:"put it into ~stub" ("let%optimistic add_note text = Note.add text let add_note = " ^ by_hand)
  && is_told_of_a_method ~that:"nothing would charge it" ("let[@limit 1, 1.] add_note = " ^ by_hand)
  && is_told_of_a_method ~that:"under the same name" "let%authorize add text = () let add_note (text : string) : unit = Note.add text"
  && is_told_of_a_method ~that:"a method has one let%authorize" (authorize ^ authorize ^ "let add_note (text : string) : unit = Note.add text")

let%test "a limit that is none, or that would let nobody in, is told" =
  let limited rule = "let[@limit " ^ rule ^ "] add_note (text : string) : unit = Note.add text" in
  is_fine (limited "1, 1.")
  && is_told_of_a_method ~that:"would let nobody call this method" (limited "0, 1.")
  && is_told_of_a_method ~that:"write a method's rate limit as [@limit burst, per_second]" (limited "10")

let%test "a guard sees what stands above it, also what stands below the method" =
  let server =
    on_the_server A_method "web/methods/add_note.mlx"
      {|let above = 1 let add_note (text : string) : unit = Note.add text let between = "empty" let%authorize add_note text = check between text let below = 2|}
  in
  let up_to_the_method =
    let rec at i = if String.starts_with ~prefix:"let add_note" (String.sub server i (String.length server - i)) then i else at (i + 1) in
    String.sub server 0 (at 0)
  in
  let place = Hunt_unit.contains up_to_the_method in
  place "let above" && place "let between" && (not (place "let below")) && Hunt_unit.contains server "let below"

let%test "a plain .ml is a helper of the server's, also when it is named like its function" =
  Hunt_unit.contains (on_the_server A_method "web/methods/slugify.ml" "let slugify (title : string) : string = String.trim title") "let slugify (title : string)"

(* What the browser gets of a file that has a part for the server: never the word "secret", and all that its own part needs. *)

(* [keeps] stands in the browser's copy; no secret does; the server has all of it *)
let%fixture is_clean ?(keeps = []) kind path text =
  let browser = in_the_browser kind path text and server = on_the_server kind path text in
  let wrong =
    (if Hunt_unit.contains browser "secret" then [ "has a secret" ] else [])
    @ (if is_refused browser || is_refused server then [ "is refused" ] else [])
    @ (if Hunt_unit.contains server "secret" then [] else [ "is without its secret on the server" ])
    @ List.filter_map (fun part -> if Hunt_unit.contains browser part then None else Some ("lacks " ^ part)) keeps
  in
  if wrong <> [] then Printf.eprintf "%s\n  %s\nthe browser gets:\n%s\n" text (String.concat ", " wrong) browser;
  wrong = []

(* the browser's copy is not made at all, and the message says [that] *)
let%fixture is_told ~that kind path text =
  let browser = in_the_browser kind path text in
  let told = is_refused browser && Hunt_unit.contains browser that in
  if not told then Printf.eprintf "%s\nthe browser gets:\n%s\n" text browser;
  told

let%fixture method_ ?keeps text = is_clean ?keeps A_method "web/methods/add_note.mlx" text

let%test "of a method the browser gets the call, and what its guess uses" =
  method_ ~keeps:[ {|Pulse.method_ "add_note"|}; "let shorten"; "let longest" ]
    {|let key = "sk-secret"
module Signer = struct let pepper = "pepper-secret" end
let sign text = Signer.pepper ^ key ^ text
let () = Setup.once "setup-secret"
let longest = 10
let shorten text = String.sub text 0 longest
let add_note (text : string) : Note.t = Note.create { Note.id = ""; text = sign (shorten text) }
let%authorize add_note text = if text = "secret" then Pulse.forbidden ~reason:"secret" ()
let%optimistic add_note text = Note.create { Note.id = ""; text = shorten text }|}

let%test "of a method written by hand the browser gets the call" =
  List.for_all
    (method_ ~keeps:[ {|Pulse.method_ "add_note"|} ])
    [
      {|let add_note = Pulse.method_ "add_note" ~args ~result ~server:(fun _ _ -> "sk-secret") ()|};
      {|let add_note = Pulse.method_ "add_note" ~args ~result ?server:(Some (fun _ _ -> "sk-secret")) @@ ()|};
      {|let server _ _ = "sk-secret" let add_note = (Pulse.method_ "add_note" ~args ~result) ~server ()|};
    ]

let%test "nothing beside a method goes along unless the call needs it, also what is included or opened" =
  method_
    {|include struct let key = "sk-secret" end
open struct let pepper = "pepper-secret" end
module rec A : sig val a : string end = struct let a = "secret" end and B : sig end = struct end
class api = object val key = "sk-secret" end
external ask : unit -> string = "secret"
let unused = "secret"
let add_note (text : string) : string = text|}

let%test "a second way to a handler is an error" =
  is_told ~that:"Write the call directly" A_method "web/methods/add_note.mlx"
    {|let declare = Pulse.method_ let other = declare "other" ~args ~result ~server:(fun _ _ -> "sk-secret") ()
let add_note (text : string) : string = text
let%optimistic add_note text = Pulse.call other text|}

let%test "a module that the guess needs and whose signature holds a secret in it is an error" =
  is_told ~that:"the module's signature would keep it" A_method "web/methods/add_note.mlx"
    {|module Text : sig val shorten : string -> string end = struct let key = "sk-secret" let shorten text = text end
let add_note (text : string) : string = text
let%optimistic add_note text = Note.add (Text.shorten text)|}

let%fixture handler ?keeps text = is_clean ?keeps A_handler "web/handlers/greet.mlx" text
let%fixture payload = {|type t = { who : string } let codec = Sift.greet let view (p : t) = Fur.text (hello p.who) |}

let%test "of a handler the browser gets the view and what it uses" =
  List.for_all
    (fun load -> handler ~keeps:[ "let view"; "let hello"; "let codec"; "let boot" ] ({|let key = "sk-secret" let hello who = "Hello, " ^ who |} ^ payload ^ load))
    [
      "let load conn = render { who = ask conn key }";
      "let guard conn = check key conn let load = fun conn -> guard conn";
      "let load : Conn.t -> t outcome = function conn -> render { who = key }";
      "and load conn = render { who = key }";
      "module Load = struct let load conn = render { who = key } end let load = Load.load";
    ]

let%test "a Data.local in a handler's view leaves its fetcher on the server too" =
  handler ~keeps:[ "local_client" ]
    {|type t = { who : string } let codec = Sift.greet
let now = Data.local "now" ~fallback:"…" (Data.Server_only.fn (fun () -> "secret"))
let view (p : t) = Fur.text (p.who ^ Data.value now)
let load conn = render { who = "secret" }|}

let%test "whatever page a handler gives, its components are asked for their data there" =
  let server = on_the_server A_handler "web/handlers/greet.mlx" (payload ^ "let hello = Fun.id let load conn = render { who = conn }") in
  Hunt_unit.contains server "Fennec.Fur.Handler.serve"

let%test "a load that the view uses is an error" =
  is_told ~that:"this is the server's alone" A_handler "web/handlers/greet.mlx"
    {|type t = { who : string } let codec = Sift.greet let load conn = render { who = "secret" } let view (p : t) = Fur.text (load p.who)|}

let%test "of a form handler the browser gets the type of its payload" =
  handler
    {|type t = { email : string } let codec = Sift.form let key = "sk-secret" let view ctx = Fur.text key let submit _ (p : t) = page (Fur.text p.email)|}

let%fixture team = "web/handlers/team.mlx"
let%fixture members = {|let key = "sk-secret" type t = { team : string } let codec = Sift.team let load conn = render { team = key } |}
let%fixture remove = {|let%action remove ~user () = Team.remove key user; stay ~flash:"secret" () |}

let%test "an action is its link on both sides, and what it does stays on the server" =
  let text = members ^ remove ^ {|let view (p : t) = Fur.text (remove ~user:p.team)|} in
  let browser = in_the_browser A_handler team text and server = on_the_server A_handler team text in
  let has = Hunt_unit.contains in
  has browser {|Action.link "remove"|} && (not (has browser "secret")) && (not (has browser "Team.remove"))
  && has server {|Action.link "remove"|} && has server "Team.remove" && has server "Fennec.Fur.Form.acting"

let%test "a form handler has actions too" =
  let text = {|type t = { name : string } let codec = Sift.form let%action resend ~(n : int) () (role : Mate.role) (t : Invite.t) = stay ()
let view f = Fur.text (resend ~n:1) let submit _ (t : t) = page (Fur.text t.name)|} in
  (* however wide the lines are *)
  let server = String.split_on_char '\n' (on_the_server A_handler team text) |> List.map String.trim |> String.concat " " in
  List.for_all (Hunt_unit.contains server) [ {|Form.part Fennec_pulse_sift.Sift.int conn "n"|}; {|Form.field Mate.role_codec conn "role"|}; "Form.whole Invite.codec conn"; "Form.acting" ]

let%test "a file without actions has nothing of them" = not (Hunt_unit.contains (on_the_server A_handler team (members ^ "let view (p : t) = Fur.text p.team")) "acting")

let%test "an action that is written in another way is told how" =
  List.for_all
    (fun (action, that) -> List.for_all (fun side -> let told = side A_handler team (members ^ action ^ " let view (p : t) = Fur.text p.team") in is_refused told && Hunt_unit.contains told that) [ in_the_browser; on_the_server ])
    [
      ("let%action remove = stay ()", "an action is a function");
      ("let%action remove ~user = stay ()", "never runs without a `()`");
      ("let%action remove () role = stay ()", "say what this field of the form is");
      ("let%action remove ~(who : Mate.t) () = stay ()", "or a closed set such as `Mate.role`");
      ("let%action remove ?user () = stay ()", "is there or not");
      ("let%action remove () = stay () let%action remove () = stay ()", "a second action `remove`");
      ("let%action rec remove () = remove ()", "one function with a name");
    ]

let%test "a file of the app that is called like a name of Fennec is told, and one that says whose it is is fine" =
  let told path = on_the_server A_handler path "let view = Fur.text \"x\"" in
  List.for_all (fun path -> is_refused (told path) && Hunt_unit.contains (told path) "is a name of Fennec") [ "web/components/form.mlx"; "collections/pulse.ml" ]
  && not (is_refused (told "web/components/order_form.mlx") || is_refused (told "collections/filter.ml"))

(* a file of an app, as each side gets it; the app has these other files *)
let%fixture of_app ?(others = []) path ~browser text =
  let files = (path, text) :: ("web/apps/shop/layout.mlx", "let view = outlet ()") :: ("web/apps/press/layout.mlx", "let static = true") :: others in
  Hunt_unit.with_files files @@ fun folder ->
  Out_channel.with_open_bin (Filename.concat folder Facts.file) (fun out -> output_string out Facts.(to_string (of_model (if browser then In_the_browser else On_the_server) (Model.read folder))));
  let source = Lexing.from_string text in
  Lexing.set_filename source (Filename.concat folder path);
  match Pprintast.string_of_structure (file_of_app (Parse.implementation source)) with
  | text -> text
  | exception exn -> ( match Location.Error.of_exn exn with Some e -> "Error: " ^ Location.Error.message e | None -> raise exn)

let%test "what is the server's by its folder is empty in the browser" =
  List.for_all
    (fun path -> of_app path ~browser:true {|let key = "secret" let view = Fur.text key|} = "" && Hunt_unit.contains (of_app path ~browser:false "let key = \"secret\" let view = key let get conn = conn") "secret")
    [ "workflows/ordering.ml"; "services/deep/stripe.ml"; "migrations/names.ml"; "seed/demo.ml"; "web/emails/welcome_mail.mlx"; "web/methods/who.ml"; "web/apps/press/index.mlx"; "web/apps/shop/feed.ml" ]

let%test "what both sides have is there on both, with the names that belong to its folder" =
  let both path that = List.for_all (fun browser -> let text = of_app path ~browser "let view = text \"x\"" in List.for_all (fun (part, is) -> Hunt_unit.contains text part = is) that) [ true; false ] in
  both "lib/money.ml" [ ("open! Fennec_names", true); ("open! Fennec_fur", false) ]
  && both "web/components/card.mlx" [ ("open! Fennec_names", true); ("open! Fennec_fur", true) ]
  && both "web/apps/shop/index.mlx" [ ("open! Fennec_names", true); ("open! Fennec_fur", true); ("let make", true) ]

let%test "a page with a load has the frame and the script of its app" =
  let text = {|type t = { n : int } let codec = Sift.n
let load conn = render { n = secret conn }
let view (t : t) = Fur.text "x"|} in
  let server = of_app "web/apps/shop/orders/id_.mlx" ~browser:false text and browser = of_app "web/apps/shop/orders/id_.mlx" ~browser:true text in
  List.for_all (Hunt_unit.contains server) [ "~template:Frames.shop"; "~styles:Styles.css"; {|~script:"/_apps/shop__orders__id_/main.js"|} ]
  && Hunt_unit.contains browser "let boot" && not (Hunt_unit.contains browser "secret")

let%test "a file of OCaml in an app is what its address answers, and nothing of it is in the browser" =
  let of_app = of_app "web/apps/shop/orders/id_.ml" in
  let text = {|(** one order *) let get ~id conn = Conn.text conn id let key = "secret" let delete ~id:_ conn = conn|} in
  let server = of_app ~browser:false text in
  of_app ~browser:true text = ""
  && List.for_all (Hunt_unit.contains server) [ "let serve ="; {|("get", (Some "one order"),|}; {|~id:(Fennec.Web_app.part conn "id")|}; {|("delete", None,|} ]
  && Hunt_unit.contains (of_app "let get ~user conn = conn" ~browser:false) "`get` asks for ~user, but this address has ~id"
  && Hunt_unit.contains (of_app "let helper = 1" ~browser:false) "is an address for machines"

let%test "a page or a layout that shows nothing is told" =
  Hunt_unit.contains (of_app "web/apps/shop/layout.mlx" ~browser:true "let static = true") "let view = <main>{outlet ()}</main>"
  && Hunt_unit.contains (of_app "web/apps/shop/index.mlx" ~browser:false "let title = \"x\"") "a page says what it shows"

let%test "a page called like something else covers it for nobody" =
  let others = [ ("web/apps/shop/order.mlx", ""); ("web/apps/shop/list/index.mlx", ""); ("collections/order.ml", "") ] in
  let text = of_app ~others "web/apps/shop/form.mlx" ~browser:false "let view = text \"x\"" in
  List.for_all (Hunt_unit.contains text) [ "module Order = Shared.Order"; "module List = Shared.List"; "module Form = Shared.Form" ]

let%test "what the outermost layout says of its app is not a part of what is drawn" =
  let text = of_app "web/apps/shop/layout.mlx" ~browser:false {|let base = "/s" let static = true let lang = "de" let view = outlet ()|} in
  Hunt_unit.contains text {|Head.lang "de"|} && not (List.exists (Hunt_unit.contains text) [ "base"; "static" ])

let%test "a file that no folder explains is told, and so is one of no app" =
  let told = Hunt_unit.contains (of_app "web/store/cart.ml" ~browser:false "let n = 1") in
  told "Error: fennec: in web/ there are apps/"
  && (match file_of_app (let source = Lexing.from_string "let a = 1" in Lexing.set_filename source "nowhere/a.ml"; Parse.implementation source) with
     | _ -> false
     | exception exn -> (match Location.Error.of_exn exn with Some e -> Hunt_unit.contains (Location.Error.message e) "belongs to no app" | None -> false))
