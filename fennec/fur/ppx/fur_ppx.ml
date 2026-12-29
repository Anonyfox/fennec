(* All that a file of an app needs: what fur.ppx does, the kinds of files that Fennec adds to it, queries and
   [[@@deriving collection]]. *)

open Ppxlib
open Fur_ppx_rules
open Fennec_layout

let in_an_app = ref false

let () =
  Driver.add_arg "-app" (Stdlib.Arg.Set in_an_app) ~doc:"the files are those of an app, and what each is stands in its folder"

let parts = [ Method_file.by_hand ]

let is_test item =
  match item.pstr_desc with
  | Pstr_extension (({ txt = "test" | "test_unit" | "prop" | "golden" | "fixture"; _ }, _), _) -> true
  | _ -> false

type file = Method | Publication | Mail of (structure -> structure) | Page_of of { live : bool; at : string list; chrome : Chrome.t } | Component

let lower_file ~browser kind str =
  let str = if browser then List.filter (fun item -> not (is_test item)) str else str in
  let leave_out ~always str = if browser then For_the_server.leave_out ~parts ~always ~others:`Leaves str else str in
  let file ~signals lower_file =
    let scope, str = Style.take str in
    lower ~scope ~signals (lower_file str)
  in
  match kind with
  (* it is the server's OCaml, where [!] reads a ref *)
  | Method -> file ~signals:false (fun str -> leave_out ~always:[ "call" ] (Method_file.lower str))
  | Publication -> file ~signals:false (fun str -> leave_out ~always:Publication_file.of_the_browser (Publication_file.lower ~browser str))
  | Mail lower -> file ~signals:false lower
  | Page_of { live; at; chrome } ->
    let lower = Page_file.lower ~browser ~live ~at ~chrome in
    file ~signals:true (fun str -> if live then leave_out ~always:[ "boot" ] (lower str) else lower str)
  | Component -> component ?for_the_browser:(if browser then Some parts else None) str

let defines_t item = match item.pstr_desc with Pstr_type (_, types) -> List.exists (fun it -> it.ptype_name.txt = "t") types | _ -> false
let is_a_function item = match item.pstr_desc with Pstr_value (_, vbs) -> List.exists (fun vb -> Tree.binds "view" vb && Called.is_function vb.pvb_expr) vbs | _ -> false
let has name str = List.exists (Tree.defines name) str
let open_names = Fennec_pulse_sift_ppx_rules.App_names.open_

let parts_of = List.filter_map (function Fur_tools.Routes.Literal _ -> None | Param part | Rest part -> Some part)

let says_who ~what str =
  if has "access" str then Ok ()
  else
    Error
      (what
     ^ " says who may open it: let access = public, let access = signed_in, let access = may Access.publish, or a function that proves it, let access ~id = Access.own_order ~id. \
        Below a layout that is closed, `opened public` opens one page")

(* the guard stands where [access] stood, behind what that uses and in front of what asks it *)
let in_place ~at str =
  match Access_file.take ~at str with
  | rest, guard when not (has "access" str) -> guard @ rest
  | _, guard -> List.concat_map (fun item -> if Tree.defines "access" item then guard else [ item ]) str

(* Where the page goes is said in the layout itself, which knows for which part of the address it stands there. A component that said it would get the page of the
   app again, with itself in it, and so on. *)
let where_the_page_goes str =
  let found = ref [] in
  let visit =
    object
      inherit Ast_traverse.iter as super

      method! expression e =
        (match e.pexp_desc with
        | Pexp_ident { txt = Lident "outlet"; _ } -> found := (e.pexp_loc, `Bare) :: !found
        | Pexp_ident { txt = Ldot (Lident "Fur", "outlet"); _ } -> found := (e.pexp_loc, `Of_fur) :: !found
        | _ -> ());
        super#expression e
    end
  in
  if has "outlet" str then [] else (visit#structure str; List.rev !found)

let has_no_outlet str =
  match where_the_page_goes str with
  | (loc, _) :: _ -> Location.raise_errorf ~loc "fennec: only a layout shows the page, with {outlet ()} in its own `view`. A component around it takes it as a child: <Shell>{outlet ()}</Shell>"
  | [] -> str

let as_a_layout ~loc ~outermost ~within str =
  let told that = Location.raise_errorf ~loc "fennec: %s" that in
  List.iter
    (fun name -> if has name str then told (Printf.sprintf "a layout has no `%s`: it has no address, and stands around pages that have one. What it shows of the visitor or of the address is what its `access` returns" name))
    [ "load"; "submit" ];
  if not outermost then
    List.iter (fun name -> if has name str then told (Printf.sprintf "`%s` is said once for the app, in the layout.mlx beside its first page" name)) [ "base"; "static" ];
  (match where_the_page_goes str with
  | [] when not (has "outlet" str) -> told "a layout shows the page that it stands around with {outlet ()}: let view = <main>{outlet ()}</main>"
  | shown -> List.iter (function loc, `Of_fur when not outermost -> Location.raise_errorf ~loc "fennec: this is the outlet of the whole app. Write {outlet ()}" | _ -> ()) shown);
  let str = App.settings str in
  if outermost then str
  else
    let loc = Location.none in
    [%stri let outlet () = Fur.outlet ~within:[%e Ast_builder.Default.estring ~loc within] ()] :: str

(* a file of an app, which is what its folder says *)
(* its model reads what is sent. Without one it would be a `codec` that nobody has written *)
let has_its_model str =
  if (has "submit" str || has "load" str) && not (has "codec" str) then
    List.iter
      (fun item ->
        match item.pstr_desc with
        | Pstr_type (_, types) when List.exists (fun d -> d.ptype_name.txt = "t") types && not (List.exists (fun d -> List.exists (fun a -> a.attr_name.txt = "deriving") d.ptype_attributes) types) ->
          Location.raise_errorf ~loc:item.pstr_loc "fennec: the `t` of a page crosses the wire, and its model says how: type t = { … } [@@@@deriving model]"
        | _ -> ())
      str

let agrees_with_the_facts ~loc (facts : Facts.t) ~page str =
  if List.assoc_opt page facts.asks <> Unproved.asked str then
    Location.raise_errorf ~loc "fennec: write `let access` at the beginning of a line, with nothing but its arguments in front of the `=`: it is read before the layout is compiled"

(* what a file of each kind can say *)
let names_of : Place.t -> string list = function
  | Page { file; _ } when Filename.check_suffix file ".ml" -> "access" :: Address_file.methods
  | Page { file; _ } when Filename.basename file = "layout.mlx" -> [ "access"; "view"; "base"; "static"; "lang" ]
  | Page _ -> [ "access"; "load"; "view"; "submit" ]
  | Method -> [ "access"; "call"; "optimistic" ]
  | Publication -> [ "access"; "query"; "visible"; "show" ]
  | Email -> [ "subject"; "view"; "from"; "endpoint"; "lang" ]
  | Seed -> [ "seed" ]
  | Component -> [ "access"; "make" ]
  | Made | Server | On_the_server | Migration | Shared -> []

let file_of_app str =
  match str with
  | [] -> []
  | first :: _ ->
    let loc = { first.pstr_loc with loc_end = first.pstr_loc.loc_start } in
    let told = function Ok it -> it | Error why -> Location.raise_errorf ~loc "fennec: %s" why in
    let folder, path = App.locate ~loc (Tree.file str) in
    let browser = App.side folder = In_the_browser in
    let markup = Filename.check_suffix (Tree.file str) ".mlx" in
    let place = told (Place.of_path path) in
    let tell warnings = if browser then [] else warnings () in
    (match place with Made | Server | Seed | Page _ -> () | _ -> App.refuse_a_name_in_reach ~loc str);
    if place <> Migration then Start_file.refuse_elsewhere str;
    Misspelt.refuse_attributes str;
    let str = Text_call.lower str in
    Misspelt.refuse ~known:(names_of place) str;
    (match place with
    | Made -> str
    | Server -> open_names (lower_file ~browser:false Component str)
    | On_the_server | Migration | Seed | Email when browser -> []
    | Component when browser && App.is_unseen folder path -> []
    | Migration -> open_names (lower_file ~browser Component (Start_file.migration ~file:(String.concat "/" path) str))
    | Seed -> open_names (lower_file ~browser Component (Start_file.seed ~file:(String.concat "/" path) str))
    | On_the_server | Shared -> open_names (lower_file ~browser Component str)
    | Component when Action_file.has_some str ->
      Limit_of.refuse_elsewhere ~but:[] str;
      let unproved = tell (fun () -> Unproved.warnings ~before:[] str (Unproved.actions ~within:[] str)) in
      let front, str = Action_file.of_a_component ~browser (has_no_outlet str) in
      App.open_fur (open_names (front @ lower_file ~browser Component str)) @ unproved
    | Email when not markup -> told (Error (Printf.sprintf "a mail is markup: name it %s.mlx. What it computes is in lib/, and what sends it in workflows/" (Tree.name_of_file str)))
    | Email ->
      let lower = if Tree.name_of_file str = "layout" then Email_file.layout ~loc else (ignore (has_no_outlet str); Email_file.mail ~loc) in
      App.open_fur (open_names (lower_file ~browser (Mail lower) str))
    | Component -> let str = has_no_outlet str in App.open_fur (open_names (lower_file ~browser Component str))
    | Method | Publication when markup -> told (Error (Printf.sprintf "nothing in here is seen, so this is OCaml: name it %s.ml" (Tree.name_of_file str)))
    | Method -> App.open_fur (open_names (lower_file ~browser Method str)) @ tell (fun () -> Unproved.(warnings ~before:[] str (takers [ "call" ] str)))
    | Publication ->
      let unproved () = if has "visible" str then [] else Unproved.(warnings ~before:[] str (takers [ "query" ] str)) in
      App.open_fur (open_names (lower_file ~browser Publication str)) @ tell unproved
    | Page { app; file } ->
      let facts = App.facts folder in
      let str = Path_call.lower facts str in
      let page = app ^ "/" ^ file in
      let is_layout = Filename.basename file = "layout.mlx" and outermost = file = "layout.mlx" in
      if markup && not (has "view" str || has "make" str) then
        told (Error (if is_layout then "a layout says what stands around its pages: let view = <main>{outlet ()}</main>" else "a page says what it shows: let view = <main>…</main>"));
      let says name = has name str in
      has_its_model str;
      if markup && not is_layout then told (Facts.agree facts ~page ~loads:(says "load") ~submits:(says "submit") ~crosses:(List.exists defines_t str));
      (* a page that is live by itself is so also in an app that is not *)
      if browser && ((List.mem app facts.static && not (List.mem page facts.live)) || not markup) then []
      else if not markup then
        let at = parts_of (Model.address app file).segments in
        let _ = told (says_who ~what:"an address for machines" str) in
        let unproved = Unproved.(warnings ~before:(Facts.before facts ~page) str (takers ~within:at Address_file.methods str)) in
        let str = in_place ~at str in
        open_names (Address_file.lower ~at (App.uncover facts str) @ App.here ~app ~file `Answers) @ unproved
      else
        let chrome = { Chrome.template = "Frames." ^ app; styles = "Styles.css"; script = "/_apps/" ^ Model.name app file ^ "/main.js" } in
        let segments = List.map Fur_tools.Routes.segment (String.split_on_char '/' (Filename.remove_extension file)) in
        let at = parts_of segments in
        let kind = if List.mem page facts.live then Page_of { live = true; at; chrome } else if List.mem page facts.plain then Page_of { live = false; at; chrome } else Component in
        if outermost then told (says_who ~what:"the layout of an app" str);
        if is_layout then agrees_with_the_facts ~loc facts ~page str;
        let lang = if outermost && not browser then [ App.lang str ] else [] in
        let str = if is_layout then as_a_layout ~loc ~outermost ~within:(Fur_tools.Routes.pattern (List.filteri (fun i _ -> i < List.length segments - 1) segments)) str else has_no_outlet str in
        let takes_the_proof = kind = Component && file <> Model.error && List.exists (fun item -> Tree.defines "view" item && is_a_function item) str in
        if takes_the_proof && not (List.mem app facts.static) then
          told
            (Error
               (if is_layout then "the layout of a live app is drawn in the browser too, which gets no data from the server this way: publish what it shows, and let view = <main>{outlet ()}</main>"
                else "a live page is drawn in the browser too, which gets no data from the server this way: publish what it shows, or let a `load` fetch it, let load order = render …"));
        let unproved () =
          let functions = [ "load"; "submit" ] @ if takes_the_proof then [ "view" ] else [] in
          if is_layout then [] else Unproved.(warnings ~before:(Facts.before facts ~page) str (takers ~within:at functions str @ actions ~within:at str))
        in
        let unproved = tell unproved in
        let str =
          if file = Model.error then begin
            List.iter (fun name -> if has name str then told (Error (Printf.sprintf "nobody asks for error.mlx, so it has no `%s`. It says what went wrong somewhere else: let view ~status ~why = <main>…</main>" name))) [ "access"; "load"; "submit" ];
            if browser then [] else lower_file ~browser kind (Page_file.view_of_an_error str)
          end
          else if kind = Component && (not is_layout) && Action_file.has_some str then begin
            Limit_of.refuse_elsewhere ~but:[] str;
            let front, str = Action_file.of_a_drawn_page ~browser ~at ~once:takes_the_proof str in
            front @ lower_file ~browser kind (if takes_the_proof then Page_file.view_of_the_proof ~at str else str)
          end
          else if browser then lower_file ~browser kind (fst (Access_file.take ~at str))
          else if takes_the_proof then
            let shows = if is_layout then (let loc = Location.none in [ [%stri let guard = Fennec.Who.shows guard] ]) else [] in
            lower_file ~browser kind (Page_file.view_of_the_proof ~at (in_place ~at str) @ shows)
          else
            match kind with
            | Component ->
              (match Access_file.made_later str with
              | [] -> ()
              | name :: _ ->
                told (Error (Printf.sprintf "`access` is asked before the page is drawn, and `%s` is made anew with each drawing. Write it into access.ml of workflows/, or inside of `access`" name)));
              let str, guard = Access_file.take ~at str in
              guard @ lower_file ~browser kind str
            | _ -> lower_file ~browser kind (in_place ~at str)
        in
        let says = if file = Model.error then `Explains else if outermost then `Frames else if kind = Component then `Shows else `Serves in
        App.open_fur (App.open_names (App.uncover facts (lang @ str @ if browser then [] else App.here ~app ~file says))) @ unproved)

let of_app str =
  let made = file_of_app str in
  Text_call.refuse_at_the_start made;
  made

let impl str = if !in_an_app then of_app str else open_names (lower_file ~browser:false Component (Text_call.lower str))

let intf signature =
  if !in_an_app then App.interface signature else Fennec_pulse_sift_ppx_rules.App_names.open_intf signature

let _ = Collection_deriver.deriver

let () = Driver.register_transformation "fennec" ~impl ~intf ~rules:Burrow_ppx_rules.Queries.rules

(* a page or a method as it is left for one of the two sides *)
type%fixture side_of = A_method | A_publication | A_page

let%fixture side ~browser kind path text =
  let source = Lexing.from_string text in
  Lexing.set_filename source path;
  let frame = { Chrome.template = "Frame.make"; styles = "Styles.css"; script = "/greet.js" } in
  let kind_of str =
    match kind with
    | A_method -> Method
    | A_publication -> Publication
    | A_page -> (
      match Model.kind_of ~loads:(has "load" str) ~submits:(has "submit" str) ~crosses:(List.exists defines_t str) with
      | Live -> Page_of { live = true; at = []; chrome = frame }
      | Plain -> Page_of { live = false; at = []; chrome = frame }
      | _ -> Component)
  in
  match (let str = Parse.implementation source in Pprintast.string_of_structure (open_names (lower_file ~browser (kind_of str) str))) with
  | text -> text
  | exception exn -> ( match Location.Error.of_exn exn with Some e -> "Error: " ^ Location.Error.message e | None -> raise exn)

let%fixture in_the_browser kind = side ~browser:true kind
let%fixture on_the_server kind = side ~browser:false kind
let%fixture is_refused text = List.exists (fun prefix -> String.starts_with ~prefix text) [ "Error: fennec: "; "Error: fur: " ]

let%fixture the_method = "web/methods/add_note.ml"
let%fixture the_publication = "web/publications/my_notes.ml"
let%fixture both kind text = let path = if kind = A_method then the_method else the_publication in [ on_the_server kind path text; in_the_browser kind path text ]
let%fixture is_told_on_both_sides kind ~that text =
  List.for_all
    (fun told ->
      let is = is_refused told && Hunt_unit.contains told that in
      if not is then Printf.eprintf "%s\n  should say %S and is\n%s\n" text that told;
      is)
    (both kind text)
let%fixture is_told_of_a_method ~that text = is_told_on_both_sides A_method ~that text
let%fixture is_told_of_a_publication ~that text = is_told_on_both_sides A_publication ~that text
let%fixture is_fine kind text = List.for_all (fun compiled -> let is = not (is_refused compiled) in if not is then prerr_endline compiled; is) (both kind text)

let%test "a method is who may, what it does, and what may be shown meanwhile" =
  List.for_all (is_fine A_method)
    [ "let access = signed_in let call ~(text : string) me : unit = Note.add me text";
      "let access = public let call () : int = Note.count []";
      "let access = signed_in let call ~(text : string) (me : string) : unit = Note.add me text";
      "let access ~id = Access.own ~id let call ~(id : string) ~(tags : string list) ~(due : float option) note : Note.t = Note.tag note tags due let optimistic ~id = Note.tag id";
      "let optimistic ~text = Note.guess text let call ~(text : string) me : unit = Note.add me text let access () = signed_in ()" ]

let%test "a method that lacks something is told what, with the way to write it" =
  is_told_of_a_method ~that:"say what `call` returns" "let access = signed_in let call ~(text : string) me = Note.add me text"
  && is_told_of_a_method ~that:"say what ~text is, as in ~(text : string)" "let access = signed_in let call ~text me : unit = Note.add me text"
  && is_told_of_a_method ~that:"a method says who may: let access = signed_in" "let call ~(text : string) me : unit = Note.add me text"
  && is_told_of_a_method ~that:"a file of web/methods/ says what is done" "let access = signed_in let add_note text = Note.add text"
  && is_told_of_a_method ~that:"what the browser sends has a name on both sides: ~(text : " "let access = signed_in let call (text : string) : unit = Note.add text"
  && is_told_of_a_method ~that:"`call` is written let call" "let access = signed_in let call ~(text : string) : unit = Note.add text"
  && is_told_of_a_method ~that:"~(tag : string option)" "let access = signed_in let call ?tag me : unit = Note.add me tag"
  && is_told_of_a_method ~that:"`call` is a function" "let access = signed_in let call = Notes.add"

let%test "who asks for what the browser does not send is told where that is said" =
  is_told_of_a_method ~that:"`access` asks for ~pack, and `call` does not" "let access ~pack = Access.member ~pack let call ~(text : string) member : unit = Note.add member text"
  && is_told_of_a_method ~that:"`optimistic` asks for ~pack" "let access = signed_in let call ~(text : string) me : unit = Note.add me text let optimistic ~pack = Note.guess pack"
  && is_told_of_a_method ~that:"has no request, so no ~conn" "let access ~conn = Access.of_conn conn let call ~(text : string) me : unit = Note.add me text"
  && is_told_of_a_publication ~that:"`visible` asks for ~pack, and `query` does not" "let access = signed_in let query () = Note.query () let visible ~pack me = Note.of_ pack me"

let%test "a name that is nearly one that counts would do nothing, and is told" =
  let rest = " let access = signed_in let query () = Note.query ()" in
  is_told_of_a_publication ~that:"nothing uses `shw`. Is it `show`" ("let shw me note = hide me note" ^ rest)
  && is_told_of_a_publication ~that:"Is it `visible`" ("let visibel me = Note.of_ me" ^ rest)
  && is_told_of_a_method ~that:"Is it `access`" "let acces = signed_in let call () : unit = ()"
  && is_fine A_publication ("let shop = 1 let show me note = hide shop me note" ^ rest)

let%test "the ways of before are told what they are now" =
  is_told_of_a_method ~that:"let optimistic ~text" "let access = signed_in let call ~(text : string) me : unit = Note.add me text let%optimistic add_note text = Note.guess text"
  && is_told_of_a_method ~that:"who may is said by `access`" "let%authorize add_note text = () let access = signed_in let call () me : unit = ()"

let%test "each stands by itself, and there is one" =
  let access = "let access = signed_in " in
  is_told_of_a_method ~that:"without `rec` and `and`" (access ^ "let rec call ~(text : string) me : unit = call ~text me")
  && is_told_of_a_method ~that:"this is a second `call`" (access ^ "let call () : unit = () let call () : unit = ()")
  && is_told_of_a_publication ~that:"this is a second `query`" (access ^ "let query () = a let query () = b")
  && is_told_of_a_publication ~that:"around this there is none" "let access = opened public let query () = Note.query ()"

let%test "a limit that is none, or that would let nobody in, or that stands where nobody keeps to it, is told" =
  let limited rule = "let access = signed_in let[@limit " ^ rule ^ "] call ~(text : string) me : unit = Note.add me text" in
  is_fine A_method (limited "1, 1.")
  && List.for_all (Hunt_unit.contains (on_the_server A_method the_method (limited "1, 1."))) [ "~burst:1"; "~per_second:1." ]
  && is_told_of_a_method ~that:"would let nobody do this" (limited "0, 1.")
  && is_told_of_a_method ~that:"write a limit as [@limit at_once, per_second]" (limited "10")
  && is_refused (on_the_server A_publication the_publication "let access = signed_in let[@limit 1, 1.] query () = Note.query ()")

let%test "what a component has of a publication, and the number of all rows only where they are counted" =
  let of_ query = in_the_browser A_publication the_publication ("let access = signed_in let query ~(tag : string) ~(limit : int) = " ^ query) in
  let plain = of_ "Note.query ~limit ()" and counted = of_ "Note.query ~limit ~total:true ()" in
  List.for_all (Hunt_unit.contains plain) [ {|define "my_notes"|}; "let live ~tag ~limit"; "let ready ~tag ~limit" ] && (not (Hunt_unit.contains plain "let total")) && Hunt_unit.contains counted "let total ~tag"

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

let%fixture method_ ?keeps text = is_clean ?keeps A_method the_method text

let%test "of a method the browser gets the call, and what its guess uses" =
  method_ ~keeps:[ {|Pulse.method_ "add_note"|}; "let call ~text"; "let shorten"; "let longest" ]
    {|let key = "sk-secret"
module Signer = struct let pepper = "pepper-secret" end
let sign text = Signer.pepper ^ key ^ text
let () = Setup.once "setup-secret"
let longest = 10
let shorten text = String.sub text 0 longest
let access ~text = if text = "secret" then Fennec.forbidden "secret"
let call ~(text : string) () : Note.t = Note.create { Note.id = ""; text = sign (shorten text) }
let optimistic ~text = Note.create { Note.id = ""; text = shorten text }|}

let%test "of a publication the browser gets the query and what that uses, and not who may see what" =
  is_clean A_publication the_publication ~keeps:[ "let live ~tag"; "let newest"; "let query" ]
    {|let key = "sk-secret"
let newest = 50
let access ~tag = Access.of_tag key tag
let query ~(tag : string) = Note.query ~where:(Note.tagged tag) ~limit:newest ()
let visible ~tag:_ member = Note.of_ "secret" member
let hidden = "secret"
let show member (note : Note.t) = if sees member then note else { note with text = hidden }|}

let%test "nothing beside a method goes along unless the call needs it, also what is included or opened" =
  method_
    {|include struct let key = "sk-secret" end
open struct let pepper = "pepper-secret" end
module rec A : sig val a : string end = struct let a = "secret" end and B : sig end = struct end
class api = object val key = "sk-secret" end
external ask : unit -> string = "secret"
let unused = "secret"
let access = public
let call ~(text : string) () : string = text|}

let%test "a second way to what the server does is an error" =
  is_told ~that:"this would take the server's code to the browser" A_method the_method
    {|let declare = Pulse.method_ let other = declare "other" ~args ~result ~server:(fun _ _ -> "sk-secret") ()
let access = public
let call ~(text : string) () : string = text
let optimistic ~text = Pulse.call other text|}

let%test "a module that the guess needs and whose signature holds a secret in it is an error" =
  is_told ~that:"the module's signature would keep it" A_method the_method
    {|module Text : sig val shorten : string -> string end = struct let key = "sk-secret" let shorten text = text end
let access = public
let call ~(text : string) () : string = text
let optimistic ~text = Note.add (Text.shorten text)|}

let%fixture page_ ?keeps text = is_clean ?keeps A_page "web/apps/shop/greet.mlx" text
let%fixture payload = {|type t = { who : string } let codec = Sift.greet let view (p : t) = Fur.text (hello p.who) |}

let%test "what a page says above its view is said with each drawing, in this order, and not at the start" =
  let titles = {|let () = Head.title "Den" let () = Head.meta "noindex" |} in
  let after first rest text =
    let rec at i part = if i + String.length part > String.length text then -1 else if String.sub text i (String.length part) = part then i else at (i + 1) part in
    let i = at 0 first in
    i >= 0 && at i rest > i
  in
  let is_said made = after "above_the_view_0 ();" "above_the_view_1 ()" made && not (after "let () =" "Head" made) in
  let form = {|type t = { who : string } let codec = Sift.greet |} ^ titles ^ {|let view () f = Fur.text "" let submit () t = ()|} in
  let live = {|type t = { who : string } let codec = Sift.greet |} ^ titles ^ {|let view (p : t) = Fur.text p.who let load () = render { who = "" }|} in
  List.for_all (fun made -> is_said made) [ on_the_server A_page "web/apps/shop/greet.mlx" form; on_the_server A_page "web/apps/shop/greet.mlx" live; in_the_browser A_page "web/apps/shop/greet.mlx" live ]

let%test "of a page with a load the browser gets the view and what it uses" =
  List.for_all
    (fun load -> page_ ~keeps:[ "let view"; "let hello"; "let codec"; "let boot" ] ({|let key = "sk-secret" let hello who = "Hello, " ^ who |} ^ payload ^ load))
    [
      "let load ~conn () = render { who = ask conn key }";
      "let check () = ask key let load = fun () -> check ()";
      "let load : unit -> t outcome = function () -> render { who = key }";
      "and load () = render { who = key }";
      "module Load = struct let load () = render { who = key } end let load = Load.load";
    ]

let%test "a Data.local in the view of a page leaves its fetcher on the server too" =
  page_ ~keeps:[ "local_client" ]
    {|type t = { who : string } let codec = Sift.greet
let now = Data.local "now" ~fallback:"…" (Data.Server_only.fn (fun () -> "secret"))
let view (p : t) = Fur.text (p.who ^ Data.value now)
let load () = render { who = "secret" }|}

let%test "whatever a page answers, its components are asked for their data there" =
  let server = on_the_server A_page "web/apps/shop/greet.mlx" (payload ^ "let hello = Fun.id let load ~conn () = render { who = conn }") in
  Hunt_unit.contains server "Fennec.Fur.Handler.serve"

let%test "a load that the view uses is an error" =
  is_told ~that:"this is the server's alone" A_page "web/apps/shop/greet.mlx"
    {|type t = { who : string } let codec = Sift.greet let load () = render { who = "secret" } let view (p : t) = Fur.text (load p.who)|}

let%test "of a form the browser gets the type of its payload" =
  page_
    {|type t = { email : string } let codec = Sift.form let key = "sk-secret" let view () ctx = Fur.text key let submit () (p : t) = page (Fur.text p.email)|}

let%fixture team = "web/apps/shop/team.mlx"
let%fixture members = {|let key = "sk-secret" type t = { team : string } let codec = Sift.team let load team = render { team = key } |}
let%fixture remove = {|let%action remove ~user team = Team.remove key team user; stay ~flash:"secret" () |}

let%test "an action is its link on both sides, and what it does stays on the server" =
  let text = members ^ remove ^ {|let view (p : t) = Fur.text (remove ~user:p.team)|} in
  let browser = in_the_browser A_page team text and server = on_the_server A_page team text in
  let has = Hunt_unit.contains in
  has browser {|Action.link "remove"|} && (not (has browser "secret")) && (not (has browser "Team.remove"))
  && has server {|Action.link "remove"|} && has server "Team.remove" && has server "Fennec.Fur.Form.acting"

let%test "a page has its styles also with an action" =
  let text = {|[%%style {css| .who { color: red } |css}] let%action leave () = stay () let view = Fur.text (leave ())|} in
  not (Hunt_unit.contains (on_the_server A_page team text) "%style")

let%test "a form has actions too" =
  let text = {|type t = { name : string } let codec = Sift.form let%action resend ~(n : int) () (role : Mate.role) (t : Invite.t) = stay ()
let view () f = Fur.text (resend ~n:1) let submit () (t : t) = page (Fur.text t.name)|} in
  (* however wide the lines are *)
  let server = String.split_on_char '\n' (on_the_server A_page team text) |> List.map String.trim |> String.concat " " in
  List.for_all (Hunt_unit.contains server) [ {|Form.part Fennec_pulse_sift.Sift.int conn "n"|}; {|Form.field Mate.role_codec conn "role"|}; "Form.whole Invite.codec conn"; "Form.acting" ]

let%test "a file without actions has nothing of them" = not (Hunt_unit.contains (on_the_server A_page team (members ^ "let view (p : t) = Fur.text p.team")) "acting")

let%test "an action that is written in another way is told how" =
  List.for_all
    (fun (action, that) -> List.for_all (fun side -> let told = side A_page team (members ^ action ^ " let view (p : t) = Fur.text p.team") in is_refused told && Hunt_unit.contains told that) [ in_the_browser; on_the_server ])
    [
      ("let%action remove = stay ()", "an action is a function");
      ("let%action remove ~user = stay ()", "never runs without");
      ("let%action remove () role = stay ()", "say what this field of the form is");
      ("let%action remove ~(who : Mate.t) () = stay ()", "or a closed set such as `Mate.role`");
      ("let%action remove ?user () = stay ()", "is there or not");
      ("let%action remove () = stay () let%action remove () = stay ()", "a second action `remove`");
      ("let%action remove ~user conn = stay ()", "gets the connection by its name, ~conn");
      ("let%action rec remove () = remove ()", "one function with a name");
    ]

let%test "a file of the app that is called like a name of Fennec is told, and one that says whose it is is fine" =
  let told path = on_the_server A_page path "let view = Fur.text \"x\"" in
  List.for_all (fun path -> is_refused (told path) && Hunt_unit.contains (told path) "is a name of Fennec") [ "web/components/form.mlx"; "collections/pulse.ml" ]
  && not (is_refused (told "web/components/order_form.mlx") || is_refused (told "collections/filter.ml"))

(* a file of an app, as each side gets it; the app has these other files *)
let%fixture of_app ?(others = []) ?(unseen = "") path ~browser text =
  let files = [ ("web/apps/shop/layout.mlx", "let view = outlet ()"); ("web/apps/press/layout.mlx", "let static = true"); ("web/emails/layout.mlx", "let from = \"\"") ] @ others @ [ (path, text) ] in
  Hunt_unit.with_files files @@ fun folder ->
  let write file text = Out_channel.with_open_bin (Filename.concat folder file) (fun out -> output_string out text) in
  write Facts.file Facts.(to_string (of_model (Model.read folder)));
  write Reached.file unseen;
  write Facts.side_file (if browser then "browser" else "server");
  let source = Lexing.from_string text in
  Lexing.set_filename source (Filename.concat folder path);
  match Pprintast.string_of_structure (file_of_app (Parse.implementation source)) with
  | text -> text
  | exception exn -> ( match Location.Error.of_exn exn with Some e -> "Error: " ^ Location.Error.message e | None -> raise exn)

let%test "what is the server's by its folder is empty in the browser [budget 300ms: writes the files of a dozen apps]" =
  List.for_all
    (fun (path, more) ->
      let of_app = of_app path ({|let access = public let key = "secret" let view = Fur.text key |} ^ more) in
      of_app ~browser:true = "" && Hunt_unit.contains (of_app ~browser:false) "secret")
    [ ("workflows/ordering.ml", ""); ("services/deep/stripe.ml", ""); ("migrations/names.ml", {|let%ensure "names" = ()|}); ("seed/demo.ml", "let seed () = ()"); ("web/emails/welcome_mail.mlx", "let subject = key");
      ("web/apps/press/index.mlx", ""); ("web/apps/shop/feed.ml", "let get ~conn () = conn") ]

let%test "a component that nothing in the browser shows is empty there, and may read on the server" =
  let of_app = of_app "web/components/totals.mlx" ~unseen:"web/components/totals.mlx\n" "let make () = Fur.text (Billing.total ())" in
  of_app ~browser:true = "" && Hunt_unit.contains (of_app ~browser:false) "Billing.total"

let%test "what both sides have is there on both, with the names that belong to its folder" =
  let both path that = List.for_all (fun browser -> let text = of_app path ~browser "let view = text \"x\"" in List.for_all (fun (part, is) -> Hunt_unit.contains text part = is) that) [ true; false ] in
  both "lib/money.ml" [ ("open! Fennec_names", true); ("open! Fennec_fur", false) ]
  && both "web/components/card.mlx" [ ("open! Fennec_names", true); ("open! Fennec_fur", true) ]
  && both "web/apps/shop/index.mlx" [ ("open! Fennec_names", true); ("open! Fennec_fur", true); ("let make", true) ]

let%fixture warned ?(layout = "let access = signed_in\nlet view = outlet ()") path text = Hunt_unit.contains (of_app path ~browser:false text ~others:[ ("web/apps/shop/layout.mlx", layout) ]) "ocaml.ppwarning"

let%fixture page = "web/apps/shop/orders/id_.mlx"
let%fixture address = "web/apps/shop/orders/id_.ml"
let%fixture publication = "web/publications/messages.ml"
let%fixture a_method = "web/methods/remove.ml"
let%fixture load = "let load () = render (Order.find id)\nlet view order = text order"

let%test "whoever hands out what an id names, without a look at who asks, is told of it [budget 300ms: writes the files of a dozen apps]" =
  warned page load && warned page "let load () ~id = render (Order.find id)\nlet view order = text order" && warned page "let access = signed_in\nlet load me = render (Order.of_ me)\nlet view order = text order\nlet%action remove _me = Order.delete id; stay ()"
  && warned address "let access = Caller.by_key\nlet get ~id ~conn _key = Conn.json conn (Order.find id)" && warned publication "let access = signed_in\nlet query ~(message : string) = Message.query ~message ()" && warned publication "let access = signed_in\nlet query ~(room : string) = Message.query ~where:Message.([%q room = room]) ()"
  && warned a_method "let access = signed_in\nlet call ~(card : string) _me : unit = Cards.remove card"

let%test "who proves it, may look, or says that it is meant, is not [budget 300ms: writes the files of a dozen apps]" =
  not (List.exists (warned page) [ "let access ~id = Access.own ~id\n" ^ load; "let access ~id:_ = signed_in ()\n" ^ load; "let access = may Access.see\n" ^ load; "let access = opened public\n" ^ load; "let view = text id" ])
  && (not (warned page load ~layout:"let access = public\nlet view = outlet ()")) && (not (warned page "let access = signed_in\nlet load me = render (Order.of_ me id)\nlet view order = text order"))
  && (not (warned page "let load () = render (Order.of_ (Accounts.me ()) id)\nlet view order = text order")) && (not (warned address "let access = Caller.by_key\nlet get ~id ~conn key = Conn.json conn (Order.find key id)"))
  && (not (warned publication "let access ~pack = Access.mate pack\nlet query ~(pack : string) ~(board : string) = Card.query ~where:Card.([%q pack = pack && board = board]) ()"))
  && (not (warned publication "let access = signed_in\nlet query ~(message : string) = Message.query ~message ()\nlet visible me = Message.of_ me")) && not (warned a_method "let access = signed_in\nlet call ~(title : string) _me : unit = Cards.add title")

let%test "a file cannot be called like what an access or a call says of Fennec, and a page can" =
  let of_app path = of_app path ~browser:false "let access = public let view = text \"x\"" in
  List.for_all (fun path -> Hunt_unit.contains (of_app path) "is Fennec's in an `access`") [ "collections/action.ml"; "workflows/mail.ml"; "web/components/accounts.mlx" ]
  && List.for_all (fun path -> not (is_refused (of_app path))) [ "collections/document.ml"; "workflows/who.ml"; "web/apps/shop/mail.mlx"; "web/apps/shop/accounts/index.mlx" ]

let%test "a page with a load has the frame and the script of its app" =
  let text = {|type t = { n : int } let codec = Sift.n
let load ~conn () = render { n = secret conn }
let view (t : t) = Fur.text "x"|} in
  let server = of_app "web/apps/shop/orders/id_.mlx" ~browser:false text and browser = of_app "web/apps/shop/orders/id_.mlx" ~browser:true text in
  List.for_all (Hunt_unit.contains server) [ "~template:Frames.shop"; "~styles:Styles.css"; {|script = "/_apps/shop__orders__id_/main.js"|} ]
  && Hunt_unit.contains browser "let boot" && not (Hunt_unit.contains browser "secret")

let%fixture one_line text = String.concat " " (List.filter (( <> ) "") (List.map String.trim (String.split_on_char '\n' text)))

let%test "a file of OCaml in an app is what its address answers, and nothing of it is in the browser" =
  let of_app = of_app "web/apps/shop/orders/id_.ml" in
  let text = {|let access = public (** one order *) let get ~id ~conn () = Conn.text conn id let key = "secret" let delete ~id:_ ~conn () = conn|} in
  let server = one_line (of_app ~browser:false text) in
  of_app ~browser:true text = ""
  && List.for_all (Hunt_unit.contains server) [ "let serve ="; {|Fennec.Web_app.on = "get"; doc = (Some "one order")|}; {|~id:(Fennec.Web_app.part conn "id")|}; {|on = "delete"; doc = None|} ]
  && Hunt_unit.contains (of_app "let access = public let get ~user () = conn" ~browser:false) "`get` asks for ~user, but this address has ~id"
  && Hunt_unit.contains (of_app "let access = public let helper = 1" ~browser:false) "is an address for machines"


let%test "an address for machines is given what is sent as its type, keeps to its limit, and takes no more than it says" =
  let of_app text = one_line (of_app "web/apps/shop/orders.ml" ~browser:false text) in
  let server = of_app {|let access = Caller.by_key type t = { url : string } let codec = 1 let[@limit 20, 10.] [@max_body 100] post ~conn key { url } = conn|} in
  List.for_all (Hunt_unit.contains server)
    [ "(Fennec.Who.limit_of guard) ~burst:20 ~per_second:10."; "post ~conn (what access has proved conn) (Fennec.Fur.Action.sent codec conn)"; "limit of post conn"; "takes = (Some 100)" ]
  && (not (Hunt_unit.contains server "[@limit"))
  && Hunt_unit.contains (of_app "let access = public let post () sent = sent") "type t = { name : string }"
  && Hunt_unit.contains (of_app "let access = public type t = int let get () sent = sent") "nothing is sent with a `get`"
  && Hunt_unit.contains (of_app "let access = public let[@limit 1, 1.] key = 1 let get ~conn () = conn") "nothing would keep to this"

let%test "error.mlx is given what it asks for of what went wrong, is the server's alone, and has no address" =
  let of_app ?(browser = false) text = one_line (of_app "web/apps/shop/error.mlx" ~browser text) in
  let text = {|let () = Head.title "Not now" let view ~why = Fur.text why|} in
  List.for_all (Hunt_unit.contains (of_app text)) [ "let make ~status ~why"; "in view ~why)" ] && of_app ~browser:true text = "" && Hunt_unit.contains (of_app {|let view = Fur.text "no"|}) "let make ~status ~why"
  && Hunt_unit.contains (of_app "let access = public let view = 1") "nobody asks for error.mlx" && Hunt_unit.contains (of_app "let view ~reason = 1") "~status and ~why"
let%fixture index = "web/apps/shop/orders/id_.mlx"

let%test "who may open a page is asked on the server, in front of what is drawn, and the browser has nothing of it" =
  let text = {|let access ~id = Access.own_order ~key:"secret" id let view = Fur.text "x"|} in
  let server = one_line (of_app index ~browser:false text) in
  List.for_all (Hunt_unit.contains server) [ "let guard = Fennec.Who.asks"; {|access ~id:(Fennec.Web_app.part conn "id")|} ]
  && (not (Hunt_unit.contains server "make () = let access"))
  && not (List.exists (Hunt_unit.contains (of_app index ~browser:true text)) [ "secret"; "access"; "guard" ])

let%test "a page with a load, a form and an address ask it themselves, wherever they are mounted" =
  let loaded = {|let key = "secret" let access = may key
type t = { n : int } let codec = Sift.n
let load user = render { n = 1 }
let view (t : t) = Fur.text "x"|}
  and submitted = {|let access = signed_in
type t = { n : int } let codec = Sift.n
let view user f = Fur.text "x"
let submit user (t : t) = page (Fur.text "x")|} in
  let server path text = one_line (of_app path ~browser:false text) in
  Hunt_unit.contains (server index loaded) "load (what access has proved conn)"
  && not (Hunt_unit.contains (of_app index ~browser:true loaded) "secret")
  && Hunt_unit.contains (server index submitted) "submit (what access has proved conn) sent"
  && Hunt_unit.contains (server "web/apps/shop/feed.ml" "let access = signed_in let get user = conn") "get (what access has proved conn)"

let%test "a function gets what access has proved, and by their names the parts of the address and the connection" =
  let calls path text parts = let server = one_line (of_app path ~browser:false text) in
    List.for_all (fun part -> Hunt_unit.contains server part || (Printf.eprintf "lacks %s in\n%s\n" part server; false)) parts in
  let id = {|~id:(Fennec.Web_app.part conn "id")|} and proof = "(what access has proved conn)" in
  calls index {|let access ~id = Access.own_order ~id
type t = { text : string } let codec = Sift.note
let load ~id ~conn order = render order
let view order (f : Form.ctx) = Fur.text order.id
let submit ~conn order t = page (Fur.text t.text)
let%action remove ~id ~line order = stay ()|}
    [ "load " ^ id ^ " ~conn " ^ proof; "view data form"; "submit ~conn " ^ proof ^ " sent"; "does remove " ^ id ^ " ~line:"; {|Action.link "remove" [("line",|}; "Fennec.Fur.Handler.given" ]
  && calls index "let access ~id = Access.own_order ~id\ntype t = { text : string } let codec = Sift.note\nlet view order f = Fur.text order.id\nlet submit order t = again []"
       [ "Handler.Render " ^ proof; "Fennec.Who.given what access has proved (fun order f ->" ]
  && calls "web/apps/shop/map_xml.ml" "let access = public let get = Paw.Sitemap.serve pages" [ "get conn" ]

let%fixture button = "web/components/save_search.mlx"

let%test "a component's action has an address of its own, and says itself who may" =
  let make = {|let make ~q () = Fur.text (save ~q)|} and view = {|let view = Fur.text (save ~q:"a")|} in
  let link = {|let save ~q = Fennec_fur_handler.Action.link ~component:"save_search" "save" [("q", (Fennec_fur_handler.Action.value Fennec_pulse_sift.Sift.string q))]|} in
  let is_right ~above ~key markup =
    let text = {|let access = may Access.save |} ^ above ^ {|let%action save ~q me = Alerts.save me |} ^ key ^ {| q; stay ~flash:"secret" () |} ^ markup in
    let server = one_line (of_app button ~browser:false text) and browser = one_line (of_app button ~browser:true text) in
    List.for_all (Hunt_unit.contains server) [ link; {|Fennec.Web_app.component "save_search" guard|}; "does save"; "secret"; "let make" ]
    && Hunt_unit.contains browser link && Hunt_unit.contains browser "let make" && not (List.exists (Hunt_unit.contains browser) [ "secret"; "Alerts"; "Access"; "guard"; "Web_app" ])
  in
  is_right ~above:{|let key = "secret" |} ~key:"key" make && is_right ~above:"" ~key:{|"secret"|} view

let%test "a page that its app draws has actions too, at its own address" =
  let page path ~access ~view =
    let text = access ^ {| let%action forget ~id me = Alerts.forget me id; stay ~flash:"secret" () let view |} ^ view ^ {| = Fur.text (forget ~id:"1")|} in
    let server = one_line (of_app path ~browser:false text) in
    List.for_all (Hunt_unit.contains server)
      [ {|Action.link "forget" [("id",|}; "let guard = Fennec.Who.does (fun conn -> ignore conn; [(\"forget\","; "does forget ~id:"; "let make ()" ]
    && not (Hunt_unit.contains (of_app path ~browser:true text) "secret")
  in
  page "web/apps/press/searches.mlx" ~access:"let access = signed_in" ~view:"me"
  && page "web/apps/press/searches.mlx" ~access:"" ~view:""
  && page "web/apps/shop/searches.mlx" ~access:"let access = signed_in" ~view:""

let%test "what `access` of a component asks for stands in each of its links" =
  let text = {|let access ~pack ~(n : int) = Access.member pack n let%action leave ~who member = Packs.leave member who; stay ()
let make () = Fur.text (leave ~who:"a" ~pack:"b" ~n:1)|} in
  let server = one_line (of_app "web/components/leave.mlx" ~browser:false text) in
  List.for_all (Hunt_unit.contains server)
    [ "let leave ~who ~pack ~n ="; {|~pack:(Fennec.Fur.Form.part Fennec_pulse_sift.Sift.string conn "pack")|}; {|~n:(Fennec.Fur.Form.part Fennec_pulse_sift.Sift.int conn "n")|} ]

let%test "a component's action that could not be right is told" =
  let is_told (text, that) = List.for_all (fun browser -> let told = of_app button ~browser text in is_refused told && Hunt_unit.contains told that) [ true; false ] in
  List.for_all is_told
    [
      ("let%action save () = stay () let make () = Fur.text save", "says itself who may do this");
      ("let access = public let%action save () = page (Fur.text \"x\") let make () = Fur.text save", "none of its own to show");
      ("let access = public let key = 1 let%action save () = Alerts.save key; stay () let view = Fur.text save", "`key` is made anew with each drawing");
      ("let access = public let[@limit 1, 1.] key = 1 let%action save () = stay () let make () = Fur.text save", "nothing would keep to this");
    ]

let%test "a limit and a size stand in front of a form and of an action, and are the server's" =
  let form = {|let access = signed_in type t = { n : int } let codec = Sift.n let view user f = Fur.text "x"
let[@limit 5, 0.1] [@max_body 100] submit user (t : t) = page (Fur.text "x") let%action[@max_body 200] more _ = stay ()|} in
  let server = one_line (of_app index ~browser:false form) and browser = one_line (of_app index ~browser:true form) in
  List.for_all (Hunt_unit.contains server)
    [ "Fennec.Who.limit ~burst:5 ~per_second:0.1"; "limit of submit conn (fun () -> submit (what access has proved conn) sent)"; "let guard = Fennec.Who.takes [100; 200] guard" ]
  && not (List.exists (Hunt_unit.contains browser) [ "limit"; "Who"; "max_body" ])

let%test "a page of a static app is drawn with the proof, and one of a live app cannot be" =
  let text = {|let access ~id = Access.own_order ~id
let view ~id order = Fur.text order.id|} in
  let server = one_line (of_app "web/apps/press/orders/id_.mlx" ~browser:false text) in
  Hunt_unit.contains server "Fennec.Who.drawn" && Hunt_unit.contains server {|view ~id:(Fur.param_or "id" "") (what access has proved conn)|}
  && of_app "web/apps/press/orders/id_.mlx" ~browser:true text = ""
  && List.for_all (fun browser -> Hunt_unit.contains (of_app index ~browser text) "a live page is drawn in the browser too") [ true; false ]

let%test "a layout is given the proof as a page is, and one further in shows the page of its part of the address" =
  let server ?(browser = false) path text = one_line (of_app path ~browser text) in
  let shown = server "web/apps/press/layout.mlx" "let static = true\nlet access = signed_in\nlet view user = Bar.make ~user (outlet ())"
  and inner = "let access ~pack = Access.mate pack\nlet view mate = Bar.make ~mate (outlet ())" in
  let still = server "web/apps/press/p/pack_/layout.mlx" inner in
  List.for_all (Hunt_unit.contains shown) [ "Fennec.Who.drawn"; "let guard = Fennec.Who.shows guard" ] && not (Hunt_unit.contains shown "~within")
  && List.for_all (Hunt_unit.contains still) [ {|let outlet () = Fur.outlet ~within:"/p/:pack" ()|}; {|access ~pack:(Fennec.Web_app.part conn "pack")|}; "let guard = Fennec.Who.shows guard" ]
  && Hunt_unit.contains (server ~browser:true "web/apps/shop/p/pack_/layout.mlx" "let access ~pack = secret pack\nlet view = outlet ()") {|~within:"/p/:pack"|}
  && not (Hunt_unit.contains (server ~browser:true "web/apps/shop/p/pack_/layout.mlx" "let access ~pack = secret pack\nlet view = outlet ()") "secret")

let%test "what a layout cannot have is told, and so is a page that is shown from elsewhere" =
  let told path text that = let text = one_line (of_app path ~browser:false text) in (is_refused text && Hunt_unit.contains text that) || (Printf.eprintf "%s\n" text; false) in
  let inner = "web/apps/press/docs/layout.mlx" and view = "\nlet view = outlet ()" in
  told inner ("let static = true" ^ view) "`static` is said once" && told inner ("let base = \"/x\"" ^ view) "`base` is said once" && told inner ("let load () = render 1" ^ view) "a layout has no `load`"
  && told inner "let view = Fur.text \"x\"" "with {outlet ()}" && told inner "let view = Fur.outlet ()" "the outlet of the whole app"
  && told "web/apps/shop/layout.mlx" "let access = signed_in\nlet view user = outlet ()" "the layout of a live app"
  && told "web/components/shell.mlx" "let make () = outlet ()" "takes it as a child" && told index "let view = outlet ()" "only a layout shows the page"

let%test "a page that is plain HTML has nothing in the browser, and what would be dead there is told" =
  let page attribute = Printf.sprintf "let load () = render 1\nlet view n = ((button ~children:[] %s ())[@JSX ])" attribute in
  of_app index ~browser:true (page "") = ""
  && Hunt_unit.contains (of_app index ~browser:false (page "")) "?live:None"
  && List.for_all (fun event -> Hunt_unit.contains (of_app index ~browser:false (page (event ^ ":(f ())"))) "this page is plain HTML") [ "~on_click"; "~onClick" ]
  && not (is_refused (of_app index ~browser:false (page {|~once:"x"|})))

let%test "a function that is written in the old way, or that lacks something, is told how" =
  let form = "type t = { n : int } let codec = Sift.n\n" in
  List.for_all
    (fun (text, that) -> let told = one_line (of_app index ~browser:false text) in (is_refused told && Hunt_unit.contains told that) || (Printf.eprintf "%s\n%s\n" text told; false))
    [
      ("let load conn = render 1\nlet view n = Fur.text n", "`load` gets the connection by its name, ~conn");
      ("type t = { n : int }\nlet view () f = Fur.text f\nlet submit () (t : t) = again []", "type t = { … } [@@deriving model]");
      (form ^ "let view () f = Fur.text f\nlet submit _conn (t : t) = again []", "`submit` gets the connection by its name");
      (form ^ "let view () f = Fur.text f\nlet submit (t : t) = again []", "let submit () (t : t) =");
      (form ^ "let view f = Fur.text f\nlet submit () (t : t) = again []", "let view () (f : Form.ctx) =");
      (form ^ "let load () = render { n = 1 }\nlet view ~id t = Fur.text id", "`view` asks for ~id");
      ("let load ?id () = render 1\nlet view n = Fur.text n", "no argument is optional");
      ("let load () = render 1\nlet view ~conn n = Fur.text n", "has no connection");
    ]

let%test "public asks nothing, and opened says so" =
  let guard text = one_line (of_app index ~browser:false (text ^ " let view = Fur.text \"x\"")) in
  Hunt_unit.contains (guard "") "let guard = Fennec.Who.anybody" && Hunt_unit.contains (guard "let access = public") "let guard = Fennec.Who.anybody"
  && Hunt_unit.contains (guard "let access = opened public") "let guard = Fennec.Who.opened Fennec.Who.anybody"
  && Hunt_unit.contains (guard "let access ~id = opened (Access.order ~id)") "Fennec.Who.opened (Fennec.Who.asks"

let%test "an app and an address that do not say who may open them are told, and so is a question that cannot be asked" =
  let told path text that = let text = of_app path ~browser:false text in is_refused text && Hunt_unit.contains text that in
  told "web/apps/shop/layout.mlx" "let view = outlet ()" "the layout of an app says who may open it"
  && told "web/apps/shop/feed.ml" "let get ~conn () = conn" "an address for machines says who may open it"
  && told index "let access ~user = f user let view = Fur.text \"x\"" "`access` asks for ~user, but this address has ~id"
  && told index "let find id = id let access ~id = find id let view = Fur.text \"x\"" "`find` is made anew with each drawing"
  && told index "let access ?id () = () let view = Fur.text \"x\"" "by their names"
  && told index "let rec access () = access () let view = Fur.text \"x\"" "without `rec` and `and`"

let%test "a page or a layout that shows nothing is told" =
  Hunt_unit.contains (of_app "web/apps/shop/layout.mlx" ~browser:true "let static = true") "let view = <main>{outlet ()}</main>"
  && Hunt_unit.contains (of_app "web/apps/shop/index.mlx" ~browser:false "let title = \"x\"") "a page says what it shows"

let%test "a page called like something else covers it for nobody" =
  let others = [ ("web/apps/shop/order.mlx", ""); ("web/apps/shop/list/index.mlx", ""); ("collections/order.ml", "") ] in
  let text = of_app ~others "web/apps/shop/form.mlx" ~browser:false "let view = text \"x\"" in
  List.for_all (Hunt_unit.contains text) [ "module Order = Shared.Order"; "module List = Shared.List"; "module Form = Shared.Form" ]

let%test "what the outermost layout says of its app is not a part of what is drawn" =
  let text = of_app "web/apps/shop/layout.mlx" ~browser:false {|let access = public let base = "/s" let static = true let lang = "de" let view = outlet ()|} in
  Hunt_unit.contains text {|let lang () : string option= Some "de"|} && not (List.exists (Hunt_unit.contains text) [ "base"; "static" ])

let%test "a file that no folder explains is told, and so is one of no app" =
  let told = Hunt_unit.contains (of_app "web/store/cart.ml" ~browser:false "let n = 1") in
  told "Error: fennec: in web/ there are apps/"
  && (match file_of_app (let source = Lexing.from_string "let a = 1" in Lexing.set_filename source "nowhere/a.ml"; Parse.implementation source) with
     | _ -> false
     | exception exn -> (match Location.Error.of_exn exn with Some e -> Hunt_unit.contains (Location.Error.message e) "belongs to no app" | None -> false))

let%test "a name with a letter wrong is told, and one of the author's own is not" =
  let of_app path text = of_app path ~browser:false text in
  let page = "web/apps/shop/a.mlx" and head = "let access = public " in
  let is_told path text that = Hunt_unit.contains (of_app path text) that in
  is_told page "let acces = signed_in let view = text \"x\"" "Is it `access`?"
  && is_told page (head ^ "let laod () = render 1 let view n = text n") "Is it `load`?"
  && is_told "web/methods/add.ml" "let access = public let cal () : int = 1" "Is it `call`?"
  && is_told "workflows/a.ml" "let[@wrokflow] f () = 1" "Is it [@workflow]?"
  && is_told "workflows/a.ml" "let f () = 1 [@@evry 60.]" "Is it [@every]?"
  && not (is_told page (head ^ "let loan = 3 let view = text (string_of_int loan)") "Is it")
  && not (is_told "workflows/a.ml" "let[@inline] f () = 1 let[@workflow] g () = 1 let[@cron \"0 7 * * 1\"] h () = 1" "Is it")
