open Ppxlib
open Ast_builder.Default

let refuse loc format = Location.raise_errorf ~loc ("fennec: " ^^ format)
let literal e = match e.pexp_desc with Pexp_constant (Pconst_string (text, _, _)) -> Some text | _ -> None
let text_of arguments = List.find_map (function Nolabel, e -> literal e | _ -> None) arguments

let of_call e =
  match e.pexp_desc with
  | Pexp_apply ({ pexp_desc = Pexp_ident { txt = Lident "t"; _ }; _ }, arguments) -> Option.map (fun text -> (text, arguments)) (text_of arguments)
  | _ -> None

let ours name = Longident.Ldot (Lident "Fennec_texts", name)
let call ~loc name arguments = pexp_apply ~loc (pexp_ident ~loc { txt = ours name; loc }) arguments
let list names = String.concat ", " (List.map (( ^ ) "~") names)

let made ~loc (text, arguments) =
  let labelled =
    List.filter_map
      (function
        | Labelled name, e -> Some (name, e)
        | Nolabel, e when literal e = Some text -> None
        | Nolabel, e -> refuse e.pexp_loc "t takes one text, and what stands in {braces} by its name: t \"Hello {name}\" ~name"
        | Optional _, e -> refuse e.pexp_loc "a value of a text is there or it is not: write ~ and no ?")
      arguments
  in
  let written name = Option.map (fun e -> match literal e with Some text -> (text, e) | None -> refuse e.pexp_loc "~%s is a text in quotes, for whoever translates it has to read it" name) (List.assoc_opt name labelled) in
  let many = written "many" and context = written "context" in
  let values = List.filter (fun (name, _) -> name <> "many" && name <> "context") labelled in
  let all = text ^ match many with Some (many, _) -> many | None -> "" in
  let holes = Fennec_texts.holes all and marks = Fennec_texts.marks all in
  if many <> None && not (List.mem_assoc "n" values) then refuse loc "~many is for a number: t \"{n} item\" ~many:\"{n} items\" ~n:(List.length items)";
  let holes = if many <> None && not (List.mem "n" holes) then "n" :: holes else holes in
  (match List.filter (fun name -> not (List.mem_assoc name values)) (holes @ marks) with
  | [] -> ()
  | missing -> refuse loc "this text wants %s as well" (list missing));
  List.iter
    (fun (name, (e : expression)) ->
      if not (List.mem name holes || List.mem name marks) then
        refuse e.pexp_loc "nothing in this text is called {%s}%s" name (match holes @ marks with [] -> "" | there -> ". It has " ^ list there))
    values;
  let text_ = estring ~loc text and context = Option.map snd context in
  let counted = many <> None in
  let n = [%expr __n] in
  let said =
    match (many, context) with
    | None, None -> call ~loc "say" [ (Nolabel, text_) ]
    | None, Some context -> call ~loc "say_in" [ (Nolabel, context); (Nolabel, text_) ]
    | Some (_, many), context -> call ~loc "count" (Option.fold ~none:[] ~some:(fun it -> [ (Labelled "context", it) ]) context @ [ (Nolabel, text_); (Nolabel, many); (Nolabel, n) ])
  in
  let value name =
    let e = if counted && name = "n" then [%expr Stdlib.string_of_int [%e n]] else let given = List.assoc name values in { given with pexp_loc = given.pexp_loc } in
    pexp_tuple ~loc [ estring ~loc name; e ]
  in
  let given = elist ~loc (List.map value holes) in
  let whole =
    if marks <> [] then
      let functions = elist ~loc (List.map (fun name -> let f = List.assoc name values in [%expr [%e estring ~loc name], fun __inner -> [%e f] (Fur.frag __inner)]) marks) in
      [%expr Fur.frag [%e call ~loc "pieces" [ (Labelled "text", [%expr Fur.text]); (Nolabel, said); (Nolabel, given); (Nolabel, functions) ]]]
    else if holes = [] || (holes = [ "n" ] && not (List.mem "n" (Fennec_texts.holes all))) then said
    else call ~loc "fill" [ (Nolabel, said); (Nolabel, given) ]
  in
  if counted then [%expr let __n : int = [%e List.assoc "n" values] in [%e whole]] else whole

let mapper =
  object
    inherit Ast_traverse.map as super

    method! expression e =
      let e = super#expression e in
      match of_call e with Some said -> { (made ~loc:e.pexp_loc said) with pexp_attributes = e.pexp_attributes } | None -> e
  end

(* a file with a function of its own that is called so *)
let has_its_own item =
  match item.pstr_desc with
  | Pstr_value (_, vbs) -> List.exists (fun vb -> match (vb.pvb_pat.ppat_desc, vb.pvb_expr.pexp_desc) with Ppat_var { txt = "t"; _ }, Pexp_function _ -> true | _ -> false) vbs
  | _ -> false

let lower str = if List.exists has_its_own str then str else mapper#structure str

let says = [ "say"; "say_in"; "count" ]
let is_said e = match e.pexp_desc with Pexp_ident { txt = Ldot (Lident "Fennec_texts", name); _ } -> List.mem name says | _ -> false

let looking ~into_functions found =
  object (self)
    inherit Ast_traverse.iter as super

    method! expression e =
      if is_said e || of_call e <> None then found e.pexp_loc
      else match e.pexp_desc with (Pexp_function _ | Pexp_lazy _ | Pexp_object _) when not into_functions -> () | _ -> super#expression e

    (* a test runs by itself *)
    method! extension _ = ()
    method! class_declaration _ = ignore self
  end

let is_in e =
  let found = ref false in
  (looking ~into_functions:true (fun _ -> found := true))#expression e;
  !found

let refuse_at_the_start =
  (looking ~into_functions:false (fun loc ->
       refuse loc "this text is made once, when the program starts, and nobody reads it yet, so it would stay in the language of the code. Make it a function: let title () = t \"…\""))
    #structure

let%fixture lowered text = Format.asprintf "%a" Pprintast.structure (lower (Parse.implementation (Lexing.from_string text)))
let%fixture on_one_line text = String.concat " " (List.filter (( <> ) "") (String.split_on_char ' ' (String.map (function '\n' -> ' ' | c -> c) text)))
let%fixture refusal f text = match f (lower (Parse.implementation (Lexing.from_string text))) with _ -> "" | exception e -> ( match Location.Error.of_exn e with Some e -> Location.Error.message e | None -> raise e)

let%test_unit "a text is said in the language of whoever reads it, with what it wants" =
  let becomes text what = let said = on_one_line (lowered text) in Hunt_unit.check (what ^ " in " ^ said) (Hunt_unit.contains said what) in
  becomes {|let f t = t "Open"|} {|Fennec_texts.say "Open"|};
  becomes {|let f () = t "Open" ~context:"door"|} {|Fennec_texts.say_in "door" "Open"|};
  becomes {|let f name = t "Hi {name}" ~name|} {|Fennec_texts.fill (Fennec_texts.say "Hi {name}") [("name", name)]|};
  becomes {|let f l = t "{n} item" ~many:"{n} items" ~n:(List.length l)|} {|let __n : int = List.length l in Fennec_texts.fill (Fennec_texts.count "{n} item" "{n} items" __n) [("n", (Stdlib.string_of_int __n))]|};
  becomes {|let f n = t "one" ~many:"several" ~n|} {|Fennec_texts.count "one" "several" __n|};
  becomes {|let f () = t "Read <a>it</a>" ~a:link|} {|Fur.frag (Fennec_texts.pieces ~text:Fur.text (Fennec_texts.say "Read <a>it</a>") [] [("a", ((fun __inner -> link (Fur.frag __inner))))])|}

let%test "what only is called t stays as it is" =
  List.for_all (fun text -> on_one_line (lowered text) = text) [ {|let f t = t.name|}; {|let f t x = t x|}; {|let t a = a let x = t "b"|} ]

let%test "a text that lacks something, or gets what it has no place for, is told" =
  let told text what = Hunt_unit.contains (refusal Fun.id text) what in
  told {|let f () = t "Hi {name} of {pack}" ~name|} "wants ~pack" && told {|let f () = t "Hi {name}" ~nme:1 ~name|} "nothing in this text is called {nme}. It has ~name"
  && told {|let f () = t "{n} item" ~many:"{n} items"|} "for a number" && told {|let f x = t "Open" ~context:x|} "text in quotes" && told {|let f () = t "Read <a>it</a>"|} "wants ~a"

let%test "a text is not made before somebody reads it" =
  let told text = refusal refuse_at_the_start text <> "" in
  told {|let title = t "Den"|} && told {|let titles = [ ("a", t "Den") ]|} && told {|module M = struct let title = t "Den" end|}
  && not (told {|let title () = t "Den"|} || told {|let title = lazy (t "Den")|} || told {|let%test "x" = t "Den" = "Den"|})
