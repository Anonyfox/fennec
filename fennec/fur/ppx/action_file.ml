open Ppxlib
open Fur_ppx_rules
open Ast_builder.Default

let refuse loc format = Location.raise_errorf ~loc ("fennec: " ^^ format)
let example = "as in `let%action remove ~user () = …; stay ()`"

(** [let%action remove ~user () = Team.remove user; stay ~flash:"Removed" ()] is what one more button or form of a page does, server-side, in the
    same .mlx as its markup: a post handler, a row action, delete, resend, a second form. In the view it is its link:
    [<form method="post" action=(remove ~user:mate.user)>]. Labelled arguments stand in the link, those behind [()] are fields of the form:
    [(role : Mate.role)], or all of it, [(t : Invite.t)]. It answers with [stay ()], [redirect url] or [page view], as a [submit] does; a refusal is
    the alert on the page. Works without JavaScript; mount the file with [Paw.form]. *)

let of_item item =
  match item.pstr_desc with
  | Pstr_extension (({ txt = "action"; loc }, payload), _) -> (
    match payload with
    | PStr [ { pstr_desc = Pstr_value (Nonrecursive, [ ({ pvb_pat = { ppat_desc = Ppat_var name; _ }; _ } as vb) ]); _ } ] -> Some (name, vb.pvb_expr)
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

type argument = Connection | In_the_link of string * expression | Proof | Sent of string * expression | All_that_is_sent of expression

(* what each argument is, by how it is written *)
let arguments name body =
  let params = match body.pexp_desc with Pexp_function (params, _, _) -> params | _ -> refuse body.pexp_loc "an action is a function, %s" example in
  let seen = ref false in
  let of_param p =
    let loc = p.pparam_loc in
    match p.pparam_desc with
    | Pparam_val (Labelled "conn", None, _) -> Connection
    | Pparam_val (Labelled label, None, pattern) ->
      let typ = match named pattern with Some (_, Some typ) -> typ | _ -> [%type: string] in
      In_the_link (label, codec ~loc typ)
    | Pparam_val (Nolabel, None, _) when not !seen -> seen := true; Proof
    | Pparam_val (Nolabel, None, pattern) -> (
      match named pattern with
      | Some (_, Some { ptyp_desc = Ptyp_constr ({ txt = Lident "t"; _ }, []); _ }) -> All_that_is_sent [%expr codec]
      | Some (_, Some { ptyp_desc = Ptyp_constr ({ txt = Ldot (path, "t"); _ }, []); _ }) -> All_that_is_sent (pexp_ident ~loc { txt = Ldot (path, "codec"); loc })
      | Some (field, Some typ) -> Sent (field, codec ~loc typ)
      | _ -> refuse loc "say what this field of the form is, as in `(role : string)`. What stands in the link has a label: `~user`")
    | _ -> refuse loc "an argument of an action is there or not, %s" example
  in
  let arguments = List.map of_param params in
  if not !seen then refuse body.pexp_loc "`%s` never runs without a `()` behind what stands in its link, %s" name example;
  arguments

let link ~loc name arguments =
  let values =
    List.filter_map (function In_the_link (label, codec) -> Some [%expr [%e estring ~loc label], Fennec_fur_handler.Action.value [%e codec] [%e evar ~loc label]] | _ -> None) arguments
  in
  List.fold_right
    (fun argument rest -> match argument with In_the_link (label, _) -> pexp_fun ~loc (Labelled label) None (pvar ~loc label) rest | _ -> rest)
    arguments
    [%expr Fennec_fur_handler.Action.link [%e estring ~loc name] [%e elist ~loc values]]

(* what it does, out of a request *)
let run ~loc name arguments =
  let given = function
    | Connection -> (Labelled "conn", [%expr conn])
    | In_the_link (label, codec) -> (Labelled label, [%expr Fennec.Fur.Form.part [%e codec] conn [%e estring ~loc label]])
    | Proof -> (Nolabel, [%expr ()])
    | Sent (field, codec) -> (Nolabel, [%expr Fennec.Fur.Form.field [%e codec] conn [%e estring ~loc field]])
    | All_that_is_sent codec -> (Nolabel, [%expr Fennec.Fur.Form.whole [%e codec] conn])
  in
  [%expr [%e estring ~loc name], fun conn -> ignore conn; [%e pexp_apply ~loc (evar ~loc ("does " ^ name)) (List.map given arguments)]]

let lower ~browser str =
  let loc = Location.none in
  let runs = ref [] in
  let of_one item =
    match of_item item with
    | None -> [ item ]
    | Some (name, body) ->
      if List.mem_assoc name.txt !runs then refuse name.loc "a second action `%s` in one file" name.txt;
      let arguments = arguments name.txt body in
      runs := (name.txt, run ~loc name.txt arguments) :: !runs;
      let does =
        if browser then For_the_server.only body
        else
          [%expr
            let open Fennec in
            let module Conn = Paw.Conn in
            let open Fennec.Fur.Form in
            [%e body]]
      in
      [ [%stri let [%p pvar ~loc ("does " ^ name.txt)] = [%e does]]; { item with pstr_desc = Pstr_value (Nonrecursive, [ value_binding ~loc:item.pstr_loc ~pat:(ppat_var ~loc:name.loc name) ~expr:(link ~loc name.txt arguments) ]) } ]
  in
  let str = List.concat_map of_one str in
  (str, List.rev_map snd !runs)

let around ~chrome actions serve =
  let loc = Location.none in
  if actions = [] then serve else pexp_apply ~loc [%expr Fennec.Fur.Form.acting] (chrome @ [ (Labelled "actions", elist ~loc actions); (Nolabel, serve) ])
