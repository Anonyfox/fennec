open Ppxlib
open Fur_ppx_rules
open Ast_builder.Default

let told loc format = Location.raise_errorf ~loc ("fennec: " ^^ format)
let example = "let subject (order : Order.t) = \"Order \" ^ order.number and, below it, let view (order : Order.t) = <p>…</p>"

let binding name str = List.find_map (fun item -> match item.pstr_desc with Pstr_value (_, vbs) -> List.find_opt (Tree.binds name) vbs | _ -> None) str

let params e =
  match e.pexp_desc with
  | Pexp_function (params, _, Pfunction_body _) ->
    List.filter_map (fun p -> match p.pparam_desc with Pparam_val (label, _, _) -> Some (label, p.pparam_loc) | Pparam_newtype _ -> None) params
  | _ -> []

(* The arguments of [view] have a name each. [subject] takes them too, or those with a label that it wants. *)
let named params = List.mapi (fun i (label, _) -> (label, "a" ^ string_of_int i)) params

let of_the_view ~among (label, loc) =
  match List.assoc_opt label among with
  | Some name -> (label, evar ~loc:Location.none name)
  | None -> told loc "`view` has no such argument, and `subject` gets what `view` gets: %s" example

let subject_gets ~loc given wanted =
  let plain all = List.filter (fun (label, _) -> label = Nolabel) all in
  let wanted_plain = plain wanted in
  if List.length wanted_plain > List.length (plain given) then told loc "`subject` has more arguments than `view`, and gets the same: %s" example;
  let left = ref (plain given) in
  List.map
    (fun (label, loc) ->
      if label = Nolabel then (match !left with (_, name) :: rest -> left := rest; (Nolabel, evar ~loc:Location.none name) | [] -> assert false)
      else of_the_view ~among:given (label, loc))
    wanted

let called f arguments = if arguments = [] then f else pexp_apply ~loc:Location.none f arguments

(* what [name] says here, or else in the layout *)
let some_of str name = if binding name str = None then pexp_ident ~loc:Location.none { txt = Ldot (Lident "Layout", name); loc = Location.none } else evar ~loc:Location.none name

let as_options =
  Tree.map_bindings (fun vb ->
      if Tree.binds "endpoint" vb || Tree.binds "lang" vb then
        let loc = Location.none in
        { vb with pvb_expr = [%expr Some ([%e vb.pvb_expr] : string)] }
      else vb)

(** [let subject order = …] writes an email template: a file of web/emails/ has a subject and [let view order = <p>…</p>], and
    [Order_shipped.send_to address order] sends the email. An order confirmation, a welcome mail, a newsletter. *)
let mail ~loc:at str =
  (* what is said in a language is said when it is sent, and not when the program starts *)
  let later vb = (Tree.binds "subject" vb || Tree.binds "view" vb) && params vb.pvb_expr = [] && Text_call.is_in vb.pvb_expr in
  let is_later name = match binding name str with Some vb -> later vb | None -> false in
  let subject_later = is_later "subject" and view_later = is_later "view" in
  let str = Tree.map_bindings (fun vb -> if later vb then let loc = Location.none in { vb with pvb_expr = [%expr fun () -> [%e vb.pvb_expr]] } else vb) str in
  let find name = match binding name str with Some vb -> vb.pvb_expr | None -> told at "a mail has a `subject` and a `view`: %s" example in
  let subject = find "subject" and view = find "view" in
  let given = if view_later then [] else named (params view) in
  let unit = let loc = Location.none in [ (Nolabel, [%expr ()]) ] in
  let loc = Location.none in
  let subject = called [%expr subject] (if subject_later then unit else subject_gets ~loc:subject.pexp_loc given (params subject)) in
  let view = called [%expr view] (if view_later then unit else List.map (fun (label, name) -> (label, evar ~loc name)) given) in
  let takes body = List.fold_right (fun (label, name) body -> pexp_fun ~loc label None (pvar ~loc name) body) given body in
  let passes f = called f (List.map (fun (label, name) -> (label, evar ~loc name)) given) in
  let made =
    [%str
      let mail_to ?cc ?bcc ?reply_to ?attachments ?lang to_ =
        [%e
          takes
            [%expr
              Fennec.Texts.for_somebody (match lang with None -> [%e some_of str "lang"] | said -> said) @@ fun () ->
              Fennec.Mail.of_view ?cc ?bcc ?reply_to ?attachments ~lang:(Fennec_texts.lang ()) ?endpoint:[%e some_of str "endpoint"]
                ~from:(Fennec.Mail.Address.of_string [%e some_of str "from"]) ~to_:[ to_ ] ~subject:[%e subject] (Layout.view (fun () -> [%e view]))]]

      let send_to ?cc ?bcc ?reply_to ?attachments ?lang to_ = [%e takes [%expr Fennec.Mail.post [%e passes [%expr mail_to ?cc ?bcc ?reply_to ?attachments ?lang to_]]]]]
  in
  (* behind the last thing that it needs, so that the tests below can say it *)
  let needed item = List.exists (fun name -> Tree.defines name item) [ "subject"; "view"; "from"; "lang"; "endpoint" ] in
  let rec put ~left = function
    | [] -> []
    | item :: rest ->
      let left = if needed item then left - 1 else left in
      if needed item && left = 0 then (item :: made) @ rest else item :: put ~left rest
  in
  put ~left:(List.length (List.filter needed str)) (as_options str)

let layout ~loc:at str =
  if binding "from" str = None then told at "nobody knows who these mails are from. The layout of web/emails/ says it: let from = \"The Shop <orders@shop.example>\"";
  List.iter
    (fun name -> if binding name str <> None then told at "a layout has no `%s`: it stands around mails that have one" name)
    [ "subject"; "access" ];
  let loc = Location.none in
  let unsaid name = if binding name str = None then [ [%stri let [%p pvar ~loc name] : string option = None] ] else [] in
  let around =
    Tree.map_bindings (fun vb ->
        if not (Tree.binds "view" vb) then vb
        else if params vb.pvb_expr <> [] then told vb.pvb_loc "the layout of the mails is the same for all of them, and shows each with {outlet ()}: let view = <main>{outlet ()}</main>"
        else { vb with pvb_expr = [%expr fun (outlet : unit -> Fur.vnode) -> ([%e vb.pvb_expr] : Fur.vnode)] })
  in
  unsaid "lang" @ unsaid "endpoint" @ as_options (around str) @ if binding "view" str = None then [ [%stri let view (outlet : unit -> Fur.vnode) = outlet ()] ] else []

let%fixture parsed text = Parse.implementation (Lexing.from_string text)
let%fixture made text = Pprintast.string_of_structure (mail ~loc:Location.none (parsed text))
let%fixture refusal f text = match f ~loc:Location.none (parsed text) with _ -> "" | exception e -> ( match Location.Error.of_exn e with Some e -> Location.Error.message e | None -> raise e)

let%test_unit "a mail is sent with what its view wants, and its subject gets of that what it wants" =
  let has what text = Hunt_unit.check what (Hunt_unit.contains (String.concat " " (List.filter (( <> ) "") (String.split_on_char ' ' (String.map (function '\n' -> ' ' | c -> c) (made text))))) what) in
  has "~subject:(subject a0)" "let subject order = order\nlet view order = order";
  has "~subject:(subject ~name:a0)" "let subject ~name = name\nlet view ~name ~url = name ^ url";
  has "(fun () -> view ~name:a0 ~url:a1)" "let subject ~name = name\nlet view ~name ~url = name ^ url";
  has "~subject (Layout.view" "let subject = \"Welcome\"\nlet view ~name = name";
  has "let subject () = Fennec_texts.say \"Welcome\"" "let subject = Fennec_texts.say \"Welcome\"\nlet view ~name = name";
  has "~subject:(subject ())" "let subject = Fennec_texts.say \"Welcome\"\nlet view ~name = name";
  has "of_string Layout.from" "let subject = \"\"\nlet view = 1";
  has "of_string from" "let from = \"a@x.test\"\nlet subject = \"\"\nlet view = 1"

let%test "what a mail or its layout lacks is said" =
  let says f text what = Hunt_unit.contains (refusal f text) what in
  says mail "let view = 1" "has a `subject`" && says mail "let subject ~who = who\nlet view ~name = name" "no such argument"
  && says mail "let subject a b = a ^ b\nlet view a = a" "more arguments"
  && says layout "let view = outlet ()" "who these mails are from" && says layout "let from = \"\"\nlet view ~a = a" "the same for all"
