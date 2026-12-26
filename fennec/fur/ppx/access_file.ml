open Ppxlib
open Fur_ppx_rules
open Ast_builder.Default

(** [let access = signed_in] says who may open a page: require login for a page, or for a whole app in its [layout.mlx]; restrict a page
    to admins with [let access = in_role Fennec.Accounts.Roles.Role.admin], or to a permission with [let access = may Access.publish].
    [let access = public] is for everybody, and [let access ~id = Access.own_order ~id] proves that this record is the visitor's.
    The layout is asked first, then those in the folders, [settings/layout.mlx], then the page; [let access = opened public] opens one page below a closed layout, as the login. A guest is
    sent to the login page and comes back. *)

let find str = List.find_opt (Tree.defines "access") str

let binding item =
  match item.pstr_desc with
  | Pstr_value (Nonrecursive, [ vb ]) -> vb
  | _ -> Location.raise_errorf ~loc:item.pstr_loc "fennec: `access` stands by itself, without `rec` and `and`: let access = signed_in"

(* [opened public], also behind parameters *)
let rec without_opened e =
  match e.pexp_desc with
  | Pexp_apply ({ pexp_desc = Pexp_ident { txt = Lident "opened"; _ }; _ }, [ (Nolabel, inner) ]) -> (true, inner)
  | Pexp_function (params, typed, Pfunction_body body) ->
    let is, body = without_opened body in
    (is, { e with pexp_desc = Pexp_function (params, typed, Pfunction_body body) })
  | _ -> (false, e)

let parts e =
  let of_param p = match p.pparam_desc with Pparam_val (Labelled part, None, pattern) when part <> "conn" -> Some (part, pattern) | _ -> None in
  match e.pexp_desc with Pexp_function (params, _, _) -> List.filter_map of_param params | _ -> []

let asks_for str = match find str with Some item -> parts (snd (without_opened (binding item).pvb_expr)) | None -> []

let question ?(conn = fun _ -> let loc = Location.none in [%expr conn]) ~part e =
  let loc = e.pexp_loc in
  let argument p =
    match p.pparam_desc with
    | Pparam_val (Labelled "conn", None, _) -> (Labelled "conn", conn p.pparam_loc)
    | Pparam_val (Labelled name, None, _) -> (Labelled name, part (name, p.pparam_loc))
    | Pparam_val (Nolabel, None, _) -> (Nolabel, [%expr ()])
    | _ -> Location.raise_errorf ~loc:p.pparam_loc "fennec: `access` asks for parts of the address by their names, as in `let access ~id = Access.own_order ~id`"
  in
  let arguments = match e.pexp_desc with Pexp_function (params, _, _) -> List.map argument params | _ -> [ (Nolabel, [%expr ()]) ] in
  pexp_apply ~loc (evar ~loc "access") arguments

(* a question without its last argument asks nothing: that is an error in every build *)
let strict ~loc asked =
  let strict name = Tree.warning ~loc name "+5" in
  { [%expr ignore [%e asked]] with pexp_attributes = [ strict "ocaml.warning"; strict "ocaml.warnerror" ] }

(* no name that anybody could write *)
let proof = "what access has proved"
let proved = let loc = Location.none in [%expr [%e evar ~loc proof] conn]
let typed = let loc = Location.none in [%expr Fennec.Who.given [%e evar ~loc proof]]
let that_is value = let loc = Location.none in pstr_value ~loc Nonrecursive [ value_binding ~loc ~pat:(pvar ~loc proof) ~expr:value ]

(* with the words of [Fennec.Who] at hand *)
let in_words item vb e =
  let loc = Location.none in
  let access =
    [%expr
      let open Fennec.In_reach in
      let module Conn = Paw.Conn in
      let open Fennec.Who in
      [%e e]]
  in
  { item with pstr_desc = Pstr_value (Nonrecursive, [ { vb with pvb_expr = access } ]) }

let of_the_wire ~part item =
  let vb = binding item in
  match without_opened vb.pvb_expr with
  | true, _ -> Location.raise_errorf ~loc:vb.pvb_loc "fennec: `opened` opens a page below a closed layout, and around this there is none: let access = public"
  | false, e ->
    let loc = Location.none in
    let question = question ~conn:(fun loc -> part ("conn", loc)) in
    (* it is never run, and only says of what type the proof is *)
    let proves = [%expr fun _ -> [%e question ~part:(fun _ -> [%expr assert false]) e]] in
    ([ in_words item vb e; that_is proves ], question ~part e)

let is_public e = match e.pexp_desc with Pexp_ident { txt = Lident "public"; _ } -> true | _ -> false

let take_with ~part str =
  match find str with
  | None ->
    let loc = Location.none in
    (str, [ that_is [%expr fun _ -> ()]; [%stri let guard = Fennec.Who.anybody] ])
  | Some item ->
    let vb = binding item in
    let opened, e = without_opened vb.pvb_expr in
    let asked = question ~part e in
    (* no place, so that nobody is told of an open that they don't use *)
    let loc = Location.none in
    let proves, guard =
      if is_public e then ([%expr fun _ -> ()], [%expr Fennec.Who.anybody])
      else ([%expr Fennec.Who.once (fun conn -> ignore conn; [%e asked])], [%expr Fennec.Who.asks (fun conn -> [%e strict ~loc:e.pexp_loc proved])])
    in
    let guard = if opened then [%expr Fennec.Who.opened [%e guard]] else guard in
    ( List.filter (fun other -> other != item) str,
      [ in_words item vb e; that_is proves; [%stri let guard = [%e guard]] ] )

let take ~at = take_with ~part:(Called.part ~at ~of_:"access")

let made_before item str =
  let used = Hashtbl.create 8 in
  let visit =
    object
      inherit Ast_traverse.iter as super
      method! expression e =
        (match e.pexp_desc with Pexp_ident { txt = Lident name; _ } -> Hashtbl.replace used name () | _ -> ());
        super#expression e
    end
  in
  visit#structure_item item;
  let rec before = function [] -> [] | it :: _ when it == item -> [] | it :: rest -> it :: before rest in
  List.concat_map
    (fun it ->
      match it.pstr_desc with
      | Pstr_value (_, vbs) -> List.filter_map (fun vb -> match Tree.bound vb.pvb_pat with Some name when Hashtbl.mem used name -> Some name | _ -> None) vbs
      | _ -> [])
    (before str)

let made_later str = match find str with Some item -> made_before item str | None -> []
