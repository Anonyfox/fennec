open Ppxlib
open Fur_ppx_rules
open Ast_builder.Default

let refuse loc format = Location.raise_errorf ~loc ("fennec: " ^^ format)
let example = "as in `let%action remove ~user team = …; stay ()`, with what `access` has proved, or `()` where that is nothing"

(** [let%action remove ~user team = Team.remove team user; stay ~flash:"Removed" ()] is what one more button or form of a page does, server-side, in the
    same .mlx as its markup: a post handler, a row action, delete, resend, a second form. In the view it is its link:
    [<form method="post" action=(remove ~user:mate.user)>]. Labelled arguments stand in the link, the first plain one is what [access] has proved,
    [()] where that is nothing, and those behind it are fields of the form: [(role : Mate.role)], or all of it, [(t : Invite.t)]. It answers with [stay ()], [redirect url] or [page view], as a [submit] does; a refusal is
    the alert on the page. Works without JavaScript. A component has actions too, as "add to cart" or "report this": it stands on any page, so it
    says itself who may, [let access = may Access.save_search], and what [access ~id] asks for stands in the link. *)

let of_item item =
  match item.pstr_desc with
  | Pstr_extension (({ txt = "action"; loc }, payload), _) -> (
    match payload with
    | PStr [ { pstr_desc = Pstr_value (Nonrecursive, [ ({ pvb_pat = { ppat_desc = Ppat_var name; _ }; _ } as vb) ]); _ } ] -> Some (name, vb)
    | _ -> refuse loc "an action is one function with a name, %s" example)
  | _ -> None

(* the codec of what stands in a link or in one field *)
let codec ~loc typ =
  match typ.ptyp_desc with
  | Ptyp_constr ({ txt = Lident (("string" | "int" | "float" | "bool") as name); _ }, []) -> pexp_ident ~loc { txt = Ldot (Ldot (Lident "Fennec_pulse_sift", "Sift"), name); loc }
  | Ptyp_constr ({ txt = Lident name; _ }, []) when name <> "t" -> evar ~loc (name ^ "_codec")
  | Ptyp_constr ({ txt = Ldot (path, name); _ }, []) when name <> "t" -> pexp_ident ~loc { txt = Ldot (path, name ^ "_codec"); loc }
  | _ -> refuse typ.ptyp_loc "in a link or in one field stands a string, an int, a float, a bool, or a closed set such as `Mate.role`"

let named pattern =
  match pattern.ppat_desc with
  | Ppat_constraint ({ ppat_desc = Ppat_var { txt; _ }; _ }, typ) -> Some (txt, Some typ)
  | Ppat_var { txt; _ } -> Some (txt, None)
  | _ -> None

let of_label ~loc pattern = codec ~loc (match named pattern with Some (_, Some typ) -> typ | _ -> [%type: string])

type argument = Connection | In_the_address of string * expression | In_the_link of string * expression | Proof | Sent of string * expression | All_that_is_sent of expression

type place =
  | Answering of string list  (* a page that answers its address itself: the parts of that *)
  | Drawn of string list  (* one that its app draws *)
  | Anywhere of (string * expression) list  (* a component, with what [access] asks for, which stands in its links *)

(* what each argument is, by how it is written *)
let arguments ~place name body =
  let at = match place with Answering at | Drawn at -> at | Anywhere _ -> [] in
  let params = match body.pexp_desc with Pexp_function (params, _, _) -> params | _ -> refuse body.pexp_loc "an action is a function, %s" example in
  let seen = ref false in
  let of_param p =
    let loc = p.pparam_loc in
    match p.pparam_desc with
    | Pparam_val (Labelled "conn", None, _) -> Connection
    | Pparam_val (Labelled label, None, _) when List.mem label at -> In_the_address (label, Called.part ~at ~of_:name (label, loc))
    | Pparam_val (Labelled label, None, pattern) ->
      In_the_link (label, of_label ~loc pattern)
    | Pparam_val (Nolabel, None, pattern) when not !seen -> seen := true; Called.refuse_connection ~name ~usage:example pattern; Proof
    | Pparam_val (Nolabel, None, pattern) -> (
      match named pattern with
      | Some (_, Some { ptyp_desc = Ptyp_constr ({ txt = Lident "t"; _ }, []); _ }) -> All_that_is_sent [%expr codec]
      | Some (_, Some { ptyp_desc = Ptyp_constr ({ txt = Ldot (path, "t"); _ }, []); _ }) -> All_that_is_sent (pexp_ident ~loc { txt = Ldot (path, "codec"); loc })
      | Some (field, Some typ) -> Sent (field, codec ~loc typ)
      | _ -> refuse loc "say what this field of the form is, as in `(role : string)`. What stands in the link has a label: `~user`")
    | _ -> refuse loc "an argument of an action is there or not, %s" example
  in
  let arguments = List.map of_param params in
  if not !seen then refuse body.pexp_loc "behind what stands in its link `%s` gets what `access` has proved, and never runs without, %s" name example;
  arguments

(* [asked] is what [access] of a component wants to know: its link says that too, also if the action has no use for it *)
let link ~loc ?component ?(asked = []) name arguments =
  let own = List.filter_map (function In_the_link (label, codec) -> Some (label, codec) | _ -> None) arguments in
  let labels = own @ List.filter (fun (label, _) -> not (List.mem_assoc label own)) asked in
  let values = List.map (fun (label, codec) -> [%expr [%e estring ~loc label], Fennec_fur_handler.Action.value [%e codec] [%e evar ~loc label]]) labels in
  let within = match component with Some name -> [ (Labelled "component", estring ~loc name) ] | None -> [] in
  let link = pexp_apply ~loc [%expr Fennec_fur_handler.Action.link] (within @ [ (Nolabel, estring ~loc name); (Nolabel, elist ~loc values) ]) in
  match labels with
  | [] -> link
  | _ -> List.fold_right (fun (label, _) rest -> pexp_fun ~loc (Labelled label) None (pvar ~loc label) rest) labels link

(* what an action does, under a name that nobody could write *)
let does_of name = "does " ^ name

(* how large a body the address of this file takes: as much as one of what it does asks for *)
let takes str =
  let of_one item =
    match (of_item item, item.pstr_desc) with
    | Some (_, vb), _ -> [ vb ]
    | None, Pstr_value (_, vbs) -> List.filter (Tree.binds "submit") vbs
    | _ -> []
  in
  let loc = Location.none in
  match List.filter_map (fun vb -> Limit_of.max_body vb.pvb_attributes) (List.concat_map of_one str) with
  | [] -> []
  | sizes -> [ [%stri let guard = Fennec.Who.takes [%e elist ~loc sizes] guard] ]

(* what it does, out of a request *)
let run ~loc ~limit name arguments =
  let given = function
    | Connection -> (Labelled "conn", [%expr conn])
    | In_the_link (label, codec) -> (Labelled label, [%expr Fennec.Fur.Form.part [%e codec] conn [%e estring ~loc label]])
    | In_the_address (label, value) -> (Labelled label, value)
    | Proof -> (Nolabel, Access_file.proved)
    | Sent (field, codec) -> (Nolabel, [%expr Fennec.Fur.Form.field [%e codec] conn [%e estring ~loc field]])
    | All_that_is_sent codec -> (Nolabel, [%expr Fennec.Fur.Form.whole [%e codec] conn])
  in
  let does = [%expr fun () -> [%e pexp_apply ~loc (evar ~loc (does_of name)) (List.map given arguments)]] in
  [%expr [%e estring ~loc name], [%e if limit then [%expr fun () -> [%e evar ~loc (Limit_of.of_ name)] conn [%e does]] else does]]

let refuse_a_page ~place =
  let why = match place with
    | Answering _ -> None
    | Drawn _ -> Some "this page has no `load` and no `submit`, so its app draws it, and an action cannot show another one in its place"
    | Anywhere _ -> Some "a component stands on any page, so its action has none of its own to show"
  in
  object
    inherit Ast_traverse.iter as super

    method! expression e =
      (match (e.pexp_desc, why) with
      | Pexp_apply ({ pexp_desc = Pexp_ident { txt = Lident "page"; loc }; _ }, _), Some why ->
        refuse loc "%s: `stay ~flash:\"Saved\" ()`, or `redirect` to a page that says it" why
      | _ -> ());
      super#expression e
  end

let lower_in ~browser ~place str =
  let component, asked = match place with Anywhere asked -> (Some (Tree.name_of_file str), asked) | Answering _ | Drawn _ -> (None, []) in
  let proved = ref false in
  let loc = Location.none in
  let runs = ref [] in
  let of_one item =
    match of_item item with
    | None ->
      if Tree.defines Access_file.proof item then proved := true;
      [ item ]
    | Some (name, vb) ->
      let body = vb.pvb_expr in
      (refuse_a_page ~place)#expression body;
      if List.mem_assoc name.txt !runs then refuse name.loc "a second action `%s` in one file" name.txt;
      let arguments = arguments ~place name.txt body in
      let body = if !proved then Called.typed ~from:Access_file.typed body else body in
      let limit = if browser then [] else Limit_of.take name.txt vb.pvb_attributes in
      runs := (name.txt, run ~loc ~limit:(limit <> []) name.txt arguments) :: !runs;
      let does =
        if browser then For_the_server.only body
        else
          [%expr
            let open Fennec.In_reach in
            let module Conn = Paw.Conn in
            let open Fennec.Fur.Form in
            [%e body]]
      in
      limit @ [ [%stri let [%p pvar ~loc (does_of name.txt)] = [%e does]]; { item with pstr_desc = Pstr_value (Nonrecursive, [ value_binding ~loc:item.pstr_loc ~pat:(ppat_var ~loc:name.loc name) ~expr:(link ~loc ?component ~asked name.txt arguments) ]) } ]
  in
  let str = List.concat_map of_one str in
  (str, List.rev !runs)

let lower ~browser ~at str = let str, runs = lower_in ~browser ~place:(Answering at) str in (str, List.map snd runs)
let has_some str = List.exists (fun item -> of_item item <> None) str

(* Without a [make] all that stands above a [view] is made anew with each drawing. What an action does is not: it stands in front of that, with the
   modules and types that are there. *)
let in_front ~is_ours str =
  let rec go front rest = function
    | [] -> (List.rev front, List.rev rest)
    | item :: _ as here when Tree.defines "view" item -> (List.rev front, List.rev_append rest here)
    | item :: others -> (
      match item.pstr_desc with
      (* the styles belong to what is drawn, too *)
      | (Pstr_value _ | Pstr_extension _) when not (is_ours item) -> go front (item :: rest) others
      | _ -> go (item :: front) rest others)
  in
  go [] [] str

let refuse_what_is_made_anew str item =
  match Access_file.made_before item str with
  | [] -> ()
  | name :: _ ->
    refuse item.pstr_loc
      "`%s` is made anew with each drawing, and nothing is drawn here. Write it into lib/ or workflows/, or below the `=` of what needs it" name

(* [guard] is who may, what is done, and how much may come *)
let of_what_is_drawn ~browser ~place ~guard ~once str =
  let loc = Location.none in
  let access = Access_file.find str in
  if not once then List.iter (refuse_what_is_made_anew str) (Option.to_list access @ List.filter (fun item -> of_item item <> None) str);
  let guard =
    if browser then Option.fold access ~none:[] ~some:(fun access -> Tree.map_bindings (fun vb -> { vb with pvb_expr = For_the_server.only vb.pvb_expr }) [ access ])
    else guard @ takes str
  in
  let placed = match access with Some access -> List.concat_map (fun item -> if item == access then guard else [ item ]) str | None -> guard @ str in
  let lowered, runs = lower_in ~browser ~place placed in
  let does = [%stri let guard = Fennec.Who.does (fun conn -> ignore conn; [%e elist ~loc (List.map snd runs)]) guard] in
  let servers = (if access = None then [] else [ "access" ]) @ List.map (fun (name, _) -> does_of name) runs in
  if once then
    (* who may, what is done, and all that only these use *)
    ([], lowered @ [ (if browser then [%stri let () = let _ = [%e For_the_server.only (elist ~loc (List.map (fun name -> [%expr ignore [%e evar ~loc name]]) servers))] in ()] else does) ])
  else
    let is_ours item = not (List.memq item str) || List.memq item guard in
    let front, rest = in_front ~is_ours lowered in
    let is_the_servers item = List.exists (fun name -> Tree.defines name item) servers in
    ((if browser then List.filter (fun item -> not (is_the_servers item)) front else front @ [ does ]), rest)

let of_a_component ~browser str =
  let loc = Location.none in
  if Access_file.find str = None then
    refuse (List.find (fun item -> of_item item <> None) str).pstr_loc
      "a component stands on any page, also on one that is open to everybody, so it says itself who may do this: let access = signed_in, let access = may Access.publish, \
       let access ~id = Access.own_order ~id, or let access = public. What `access` asks for stands in the link";
  let asked = List.map (fun (label, pattern) -> (label, of_label ~loc:pattern.ppat_loc pattern)) (Access_file.asks_for str) in
  let part (label, _) = [%expr Fennec.Fur.Form.part [%e List.assoc label asked] conn [%e estring ~loc label]] in
  let once = List.exists (Tree.defines "make") str in
  let front, rest = of_what_is_drawn ~browser ~place:(Anywhere asked) ~guard:(snd (Access_file.take_with ~part str)) ~once str in
  let declared = if browser then [] else [ [%stri let () = Fennec.Web_app.component [%e estring ~loc (Tree.name_of_file str)] guard] ] in
  if once then ([], rest @ declared) else (front @ declared, rest)

let of_a_drawn_page ~browser ~at ~once str = of_what_is_drawn ~browser ~place:(Drawn at) ~guard:(snd (Access_file.take ~at str)) ~once str

let around actions serve =
  let loc = Location.none in
  if actions = [] then serve else [%expr Fennec.Fur.Form.acting frame ~actions:[%e elist ~loc actions] [%e serve]]
