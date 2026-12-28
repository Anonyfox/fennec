open Ppxlib
open Fur_ppx_rules
open Ast_builder.Default

let binding name str =
  List.find_map (fun item -> match item.pstr_desc with Pstr_value (_, vbs) -> List.find_opt (Tree.binds name) vbs | _ -> None) str

(* The functions find what a request is about without a word in front: Fennec's modules, [Conn], [Http] and [Cookie], and the verbs of
   their answer. [Paw] is not opened, since its type [t] would take the place of the page's. *)
let with_verbs verbs body =
  (* no place, so that nobody is told of an open that they don't use *)
  let loc = Location.none in
  [%expr
    let open Fennec.In_reach in
    let module Conn = Paw.Conn in
    let module Http = Paw.Http in
    let module Cookie = Paw.Cookie in
    [%e pexp_open ~loc (open_infos ~loc ~expr:(pmod_ident ~loc { txt = Longident.parse verbs; loc }) ~override:Fresh) body]]

let loads = { Called.name = "load"; plain = [ Access_file.proved ]; conn = true; usage = "let load () = …, or let load order = … with what `access ~id` has proved" }
let submits = { Called.name = "submit"; plain = [ Access_file.proved; evar ~loc:Location.none "sent" ]; conn = true; usage = "let submit () (t : t) = …, or let submit order (t : t) = …" }
let views = { Called.name = "view"; plain = [ evar ~loc:Location.none "data" ]; conn = false; usage = "let view order = <main>…</main>" }
let views_a_form = { views with plain = views.plain @ [ evar ~loc:Location.none "form" ]; usage = "let view () (f : Form.ctx) = …, or let view order (f : Form.ctx) = … with what `load` or `access` gives" }

let call ~at what str = match binding what.Called.name str with Some vb -> Some (Called.call ~at what vb.pvb_expr) | None -> None

(* Each function knows the type of what it gets from what stands above it, so that nobody has to write [(order : Order.t)] *)
let typed ~at str =
  let loc = Location.none in
  let load = call ~at loads str in
  let rec go ~proved ~loaded = function
    | [] -> []
    | item :: rest ->
      let from name = if name = "view" && load <> None then loaded else if proved then Some Access_file.typed else None in
      let of_one vb =
        match Tree.bound vb.pvb_pat with
        | Some (("load" | "submit" | "view") as name) -> ( match from name with Some from -> { vb with pvb_expr = Called.typed ~from vb.pvb_expr } | None -> vb)
        | _ -> vb
      in
      let item = List.hd (Tree.map_bindings of_one [ item ]) in
      let loaded = if Tree.defines "load" item then Option.map (fun load -> [%expr Fennec.Fur.Handler.given (fun conn -> ignore conn; [%e load])]) load else loaded in
      item :: go ~proved:(proved || Tree.defines Access_file.proof item) ~loaded rest
  in
  go ~proved:false ~loaded:None str

(* A page says its title above its view, [let () = Head.title "Sign in"], and that is said each time it is drawn. As it stands there OCaml would do it once, at
   the start, when there is no page. So it becomes a function where it is, and [first] calls all of them in front of the view. *)
let with_each_drawing str =
  let loc = Location.none in
  let rec go calls above = function
    | [] -> (str, Fun.id)
    | item :: _ as rest when Tree.defines "view" item ->
      (List.rev_append above rest, fun view -> List.fold_left (fun after call -> [%expr [%e call] (); [%e after]]) view calls)
    | { pstr_desc = Pstr_value (Nonrecursive, [ { pvb_pat = [%pat? ()]; pvb_expr; _ } ]); _ } :: rest ->
      let name = Printf.sprintf "above_the_view_%d" (List.length calls) in
      go (evar ~loc name :: calls) ([%stri let [%p pvar ~loc name] = fun () -> [%e pvb_expr]] :: above) rest
    | item :: rest -> go calls (item :: above) rest
  in
  go [] [] str

let view_of_the_proof ~at str =
  let loc = Location.none in
  let in_the_page part = [%expr Fur.param_or [%e estring ~loc part] ""] in
  match binding "view" str with
  | None -> str
  | Some vb ->
    let view = Called.call ~in_the_page ~at { views with plain = [ Access_file.proved ] } vb.pvb_expr in
    let str, first = with_each_drawing str in
    typed ~at str @ [ [%stri let make () = fun () -> Fennec.Who.drawn (fun conn -> ignore conn; [%e first view])] ]

(* Nothing of such a page runs in the browser, so what somebody clicks there does nothing. *)
let tell_of_what_nobody_runs =
  let is_event label = String.length label > 2 && String.starts_with ~prefix:"on" label && (label.[2] = '_' || Char.uppercase_ascii label.[2] = label.[2]) in
  let is_element e = match Tree.head e with Some name -> name <> "" && Char.lowercase_ascii name.[0] = name.[0] && not (String.contains name '.') | None -> false in
  object
    inherit Ast_traverse.iter as super

    method! expression e =
      (match e.pexp_desc with
      | Pexp_apply (_, arguments) when Tree.is_jsx e && is_element e ->
        List.iter
          (function
            | (Labelled label | Optional label), value when is_event label ->
              Location.raise_errorf ~loc:value.pexp_loc
                "fennec: this page is plain HTML, so nobody would run `%s`. Put the element into a component with `let island`, or make a form or a button of it, with `submit` or `let%%action`. A \
                 page is live in the browser if it has a `load` that gives a `type t [@@@@deriving model]`, and no `submit`" label
            | _ -> ())
          arguments
      | _ -> ());
      super#expression e
  end

let view_of_an_error str =
  let loc = Location.none in
  let view =
    match binding "view" str with
    | None -> [%expr make () ()]
    | Some vb -> Called.call ~in_the_page:(evar ~loc) ~at:[ "status"; "why" ] { views with plain = []; usage = "let view ~status ~why = <main>…</main>, or without what it does not say" } vb.pvb_expr
  in
  tell_of_what_nobody_runs#structure str;
  let str, first = with_each_drawing str in
  str @ [ [%stri let make ~status ~why = fun () -> fun () -> ignore status; ignore why; [%e first view]] ]

let of_the_browser = List.filter (fun item -> match item.pstr_desc with Pstr_type _ -> true | _ -> false)

let on_the_server ~live ~at ~chrome str =
  let loc = Location.none in
  if not live then tell_of_what_nobody_runs#structure str;
  Limit_of.refuse_elsewhere ~but:[ "submit" ] str;
  let takes = Action_file.takes str in
  let str, actions = Action_file.lower ~browser:false ~at str in
  let str, first = with_each_drawing str in
  let load = Option.value (call ~at loads str) ~default:[%expr Fennec_fur_handler.Handler.Render [%e Access_file.proved]] in
  let limit = match binding "submit" str with Some vb -> Limit_of.take "submit" vb.pvb_attributes | None -> [] in
  let serve =
    match call ~at submits str with
    | Some submit ->
      let submit = if limit = [] then submit else [%expr [%e evar ~loc (Limit_of.of_ "submit")] conn (fun () -> [%e submit])] in
      let view = Option.get (call ~at views_a_form str) in
      [%expr
        Fennec.Fur.Form.serve frame ~codec ~load:(fun () -> [%e load]) ~view:(fun data form -> [%e first view]) ~submit:(fun sent -> [%e submit])]
    | None ->
      let view = Option.get (call ~at:(if live then [] else at) views str) in
      let live =
        if live then [%expr Some { Fennec.Fur.Handler.name = [%e estring ~loc (Tree.name_of_file str)]; script = [%e estring ~loc chrome.Chrome.script]; codec }] else [%expr None]
      in
      [%expr Fennec.Fur.Handler.serve ?live:[%e live] frame ~load:(fun () -> [%e load]) ~view:(fun data -> [%e first view])]
  in
  let answers = Chrome.answering chrome str [%expr [%e Action_file.around actions serve] conn] in
  let of_one vb =
    if Tree.binds "load" vb then { vb with pvb_expr = with_verbs "Fennec_fur_handler.Handler" vb.pvb_expr }
    else if Tree.binds "submit" vb then { vb with pvb_expr = with_verbs "Fennec.Fur.Form" vb.pvb_expr; pvb_attributes = Limit_of.without vb.pvb_attributes }
    else vb
  in
  (* the names of a page open Fur, whose browser half has no [Form]: the view finds it here *)
  ([%stri module Form = Fennec.Fur.Form] :: Tree.map_bindings of_one (typed ~at str)) @ limit @ takes @ [ answers ]

let in_the_browser ~at str =
  let loc = Location.none in
  let str, _ = Action_file.lower ~browser:true ~at str in
  let str, first = with_each_drawing str in
  let name = estring ~loc (Tree.name_of_file str) in
  let of_one vb = if Tree.binds "load" vb then { vb with pvb_expr = For_the_server.only vb.pvb_expr } else vb in
  Tree.map_bindings of_one str
  @ [ [%stri
        let boot ~base =
          Fur_csr.start_page ~base ~into:Fennec_fur_handler.Handler.root (fun () -> [%e first [%expr view (Fennec_fur_handler.Handler.payload codec ~name:[%e name])]])] ]

let lower ~browser ~live ~at ~chrome str =
  if not browser then on_the_server ~live ~at ~chrome str else if live then in_the_browser ~at str else of_the_browser str
