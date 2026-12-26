open Ppxlib
open Ast_builder.Default

type t = { name : string; plain : expression list; conn : bool; usage : string }

let rec written e = match e.pexp_desc with Pexp_function (params, _, body) -> Some (params, body) | Pexp_constraint (inner, _) -> written inner | _ -> None
let is_function e = written e <> None
let refuse loc format = Location.raise_errorf ~loc ("fennec: " ^^ format)

let of_the_request part = let loc = Location.none in [%expr Fennec.Web_app.part conn [%e estring ~loc part]]

let part ?(from = of_the_request) ~at ~of_ (part, loc) =
  if List.mem part at then from part
  else
    refuse loc "`%s` asks for ~%s, but %s" of_ part
      (match at with
      | [] -> "this address has no part that changes. A folder or a file with an underscore behind its name is one: orders/id_.ml"
      | at -> "this address has " ^ String.concat " and " (List.map (( ^ ) "~") at))

let rec name_of p = match p.ppat_desc with Ppat_var { txt; _ } -> Some txt | Ppat_constraint (inner, _) -> name_of inner | _ -> None

let refuse_connection ~name ~usage pattern =
  if List.mem (name_of pattern) [ Some "conn"; Some "_conn" ] then
    refuse pattern.ppat_loc "`%s` gets the connection by its name, ~conn, if it wants it at all. The first plain argument is what `access` has proved, () where that is nothing: %s" name usage

let plain_arguments e =
  match written e with
  | None -> 0
  | Some (params, _) -> List.length (List.filter (fun p -> match p.pparam_desc with Pparam_val (Nolabel, _, _) -> true | _ -> false) params)

let call ?in_the_page ~at { name; plain; conn; usage } e =
  let loc = e.pexp_loc in
  let labelled, plain_there =
    match written e with
    | None -> ([], List.length plain)
    | Some (params, body) ->
      let labels, count =
        List.fold_left
          (fun (labels, count) p ->
            let loc = p.pparam_loc in
            match p.pparam_desc with
            | Pparam_val (Labelled "conn", None, _) when conn -> ((Labelled "conn", [%expr conn]) :: labels, count)
            | Pparam_val (Labelled "conn", None, _) -> refuse loc "`%s` shows a page and has no connection. What it needs comes from `access` or `load`" name
            | Pparam_val (Labelled label, None, _) -> ((Labelled label, part ?from:in_the_page ~at ~of_:name (label, loc)) :: labels, count)
            | Pparam_val (Nolabel, _, pattern) -> refuse_connection ~name ~usage pattern; (labels, count + 1)
            | Pparam_val _ -> refuse loc "`%s` asks for a part of the address or does not, so no argument is optional: %s" name usage
            | Pparam_newtype _ -> (labels, count))
          ([], 0) params
      in
      (List.rev labels, match body with Pfunction_cases _ -> count + 1 | Pfunction_body inner when is_function inner -> List.length plain | Pfunction_body _ -> count)
  in
  if plain_there <> List.length plain then
    refuse loc "`%s` gets %s: %s" name
      (match plain with [ _ ] -> "one plain argument, what `access` has proved, () where that is nothing" | _ -> "first what `access` has proved, () where that is nothing, and then the form")
      usage;
  pexp_apply ~loc (evar ~loc name) (labelled @ List.map (fun value -> (Nolabel, value)) plain)

let typed ~from e =
  let loc = Location.none in
  let given e = pexp_apply ~loc from [ (Nolabel, e) ] in
  let is_plain p = match p.pparam_desc with Pparam_val (Nolabel, _, _) -> true | _ -> false in
  let rec split before = function p :: _ as rest when is_plain p -> (List.rev before, rest) | p :: rest -> split (p :: before) rest | [] -> (List.rev before, []) in
  match e.pexp_desc with
  | Pexp_function (params, typ, body) -> (
    let inner params = { e with pexp_desc = Pexp_function (params, typ, body); pexp_attributes = [] } in
    match (split [] params, body) with
    | ([], []), Pfunction_cases _ | ([], _ :: _), _ -> given e
    | (before, []), Pfunction_cases _ -> { e with pexp_desc = Pexp_function (before, None, Pfunction_body (given (inner []))) }
    | (before, (_ :: _ as rest)), _ -> { e with pexp_desc = Pexp_function (before, None, Pfunction_body (given (inner rest))) }
    | (_, []), Pfunction_body _ -> e)
  | _ -> e
