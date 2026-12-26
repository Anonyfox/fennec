open Ppxlib
open Fur_ppx_rules
open Fennec_layout
open Ast_builder.Default

type taker = { name : string; run : expression; within : string list }

let rec words path = match path with Lident name -> [ name ] | Ldot (path, name) -> words path @ [ name ] | Lapply (a, b) -> words a @ words b

let rec head e =
  match e.pexp_desc with
  | Pexp_function (_, _, Pfunction_body body) | Pexp_constraint (body, _) -> head body
  | Pexp_apply (called, _) -> head called
  | Pexp_ident { txt; _ } -> String.concat "." (words txt)
  | _ -> ""

let labels e =
  match e.pexp_desc with Pexp_function (params, _, _) -> List.filter_map (fun p -> match p.pparam_desc with Pparam_val (Labelled label, _, pattern) -> Some (label, (p.pparam_loc, pattern)) | _ -> None) params | _ -> []

let asked str =
  Option.map
    (fun item ->
      let opened, e = Access_file.without_opened (Access_file.binding item).pvb_expr in
      { Proof.who = Proof.who_of (head e); looks_at = List.map fst (labels e); opened })
    (Access_file.find str)

let takers ?(within = []) names str =
  let of_one vb = match Tree.bound vb.pvb_pat with Some name when List.mem name names && Called.is_function vb.pvb_expr -> Some { name; run = vb.pvb_expr; within } | _ -> None in
  List.concat_map (fun item -> match item.pstr_desc with Pstr_value (_, vbs) -> List.filter_map of_one vbs | _ -> []) str

let actions ~within str = List.filter_map (fun item -> Option.map (fun ((name : string loc), vb) -> { name = name.txt; run = vb.pvb_expr; within }) (Action_file.of_item item)) str

(* all that it says: the modules, and the values without a module in front *)
let said run =
  let modules = Hashtbl.create 8 and values = Hashtbl.create 8 in
  let visit =
    object
      inherit Ast_traverse.iter as super

      method! longident path =
        (match List.rev (words path) with
        | [ value ] -> Hashtbl.replace values value ()
        | _ :: path -> List.iter (fun name -> Hashtbl.replace modules name ()) path
        | [] -> ());
        super#longident path
    end
  in
  visit#expression run;
  (modules, values)

(* [_me] and [()] are nobody, and so is an argument that is not there; [function] has one to choose by *)
let is_told_who_asks run =
  let rec named p =
    match p.ppat_desc with
    | Ppat_any | Ppat_construct (_, None) -> false
    | Ppat_var { txt; _ } -> not (String.starts_with ~prefix:"_" txt)
    | Ppat_constraint (inner, _) -> named inner
    | _ -> true
  in
  match run.pexp_desc with
  | Pexp_function (params, _, body) -> (
    match (List.find_map (fun p -> match p.pparam_desc with Pparam_val (Nolabel, _, pattern) -> Some pattern | _ -> None) params, body) with
    | Some pattern, _ -> named pattern
    | None, Pfunction_cases _ -> true
    | None, Pfunction_body _ -> false)
  | _ -> true

let is_text pattern = match pattern.ppat_desc with Ppat_constraint (_, { ptyp_desc = Ptyp_constr ({ txt = Lident "string"; _ }, []); _ }) -> true | _ -> false

(* [id], [order_id], what a query chooses its rows by, or [room] where the function goes to [Room] or [Rooms] *)
let is_of_a_thing ~name modules (label, (_, pattern)) =
  List.mem label [ "id"; "slug" ] || List.exists (fun suffix -> String.ends_with ~suffix label) [ "_id"; "_slug" ]
  || (name = "query" && is_text pattern)
  || Hashtbl.fold (fun name () found -> found || String.starts_with ~prefix:(String.capitalize_ascii label) name) modules false

let told ~asked { name; run; within } =
  let modules, values = said run in
  if is_told_who_asks run || Hashtbl.mem modules "Accounts" then []
  else
    let labels = List.filter (fun (label, _) -> label <> "conn") (labels run) in
    let taken =
      List.filter_map (fun ((label, (loc, _)) as one) -> if (not (List.mem label within)) && is_of_a_thing ~name modules one then Some (label, loc) else None) labels
      @ List.filter_map (fun part -> match List.assoc_opt part labels with Some (loc, _) -> Some (part, loc) | None -> if Hashtbl.mem values part then Some (part, run.pexp_loc) else None) within
    in
    (* a query has all its conditions at once, so one of them that is proved holds the others *)
    let held = name = "query" && Proof.unproved asked (List.map fst labels) <> List.map fst labels in
    if held || Proof.by_role asked then []
    else
      let unproved = Proof.unproved asked (List.map fst taken) in
      List.filter_map (fun (part, loc) -> if List.mem part unproved then Some (name, part, loc) else None) taken

let warnings ~before str takers =
  let asked = before @ Option.to_list (asked str) in
  let warning (name, part, loc) =
    let text =
      Printf.sprintf
        "fennec: whoever has signed in gets here with any ~%s, and `%s` is not told who asks. Prove that it is theirs: let access ~%s = Access.own ~%s. Or let `%s` take what `access` has \
         proved, and look there. If all of them may, say so: let access ~%s:_ = signed_in ()"
        part name part part name part
    in
    pstr_attribute ~loc (attribute ~loc ~name:{ txt = "ocaml.ppwarning"; loc } ~payload:(PStr [ pstr_eval ~loc (estring ~loc text) [] ]))
  in
  match List.concat_map (told ~asked) takers with
  | [] -> []
  | found ->
    let loc = Location.none in
    (* dune makes an error of each warning, and this one is only that *)
    let only_that = pstr_attribute ~loc (attribute ~loc ~name:{ txt = "ocaml.warnerror"; loc } ~payload:(PStr [ pstr_eval ~loc (estring ~loc "-22") [] ])) in
    only_that :: List.map warning found
