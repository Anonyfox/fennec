open Ppxlib
open Ast_builder.Default

let refuse loc format = Location.raise_errorf ~loc ("fennec: " ^^ format)

type t = (string * core_type) list

let rec codec typ =
  let loc = typ.ptyp_loc in
  let sift name = pexp_ident ~loc { txt = Ldot (Ldot (Lident "Fennec_pulse_sift", "Sift"), name); loc } in
  match typ.ptyp_desc with
  | Ptyp_constr ({ txt = Lident (("string" | "int" | "float" | "bool" | "unit") as name); _ }, []) -> sift name
  | Ptyp_constr ({ txt = Lident (("list" | "option") as name); _ }, [ of_ ]) -> pexp_apply ~loc (sift name) [ (Nolabel, codec of_) ]
  | Ptyp_constr ({ txt = Lident "t"; _ }, []) -> evar ~loc "codec"
  | Ptyp_constr ({ txt = Lident name; _ }, []) -> evar ~loc (name ^ "_codec")
  | Ptyp_constr ({ txt = Ldot (path, "t"); _ }, []) -> pexp_ident ~loc { txt = Ldot (path, "codec"); loc }
  | Ptyp_constr ({ txt = Ldot (path, name); _ }, []) -> pexp_ident ~loc { txt = Ldot (path, name ^ "_codec"); loc }
  | _ -> refuse loc "this goes from one side to the other, so it is a string, an int, a float, a bool or unit, a type with [@@deriving model], or a list or an option of one of these"

let params_of e = match e.pexp_desc with Pexp_function (params, _, body) -> (params, body) | _ -> ([], Pfunction_body e)
let is_unit p = match p.ppat_desc with Ppat_construct ({ txt = Lident "()"; _ }, None) | Ppat_any -> true | _ -> false

let read ~name ~usage e : t =
  let params, _ = params_of e in
  let is_plain p = match p.pparam_desc with Pparam_val (Nolabel, _, _) -> true | _ -> false in
  (* one behind those with a name is what [access] proved, also with its type. Alone it could be meant as what is sent, and would be who asks *)
  let is_the_proof = List.length (List.filter is_plain params) = 1 && List.exists (fun p -> not (is_plain p)) params in
  let of_param p =
    match p.pparam_desc with
    | Pparam_val (Labelled "conn", None, _) -> refuse p.pparam_loc "`%s` has no request, so no ~conn. Who asks is known everywhere, Accounts.me ()" name
    | Pparam_val (Labelled label, None, { ppat_desc = Ppat_constraint (_, typ); _ }) -> Some (label, typ)
    | Pparam_val (Labelled label, None, _) -> refuse p.pparam_loc "say what ~%s is, as in ~(%s : string): both sides read it from here" label label
    | Pparam_val (Optional label, _, _) | Pparam_val (Labelled label, Some _, _) ->
      refuse p.pparam_loc "what goes over the wire is there or it is not, so ~%s says that in its type: ~(%s : string option)" label label
    | Pparam_val (Nolabel, _, { ppat_desc = Ppat_constraint ({ ppat_desc = Ppat_var { txt; _ }; _ }, _); ppat_loc; _ }) when not is_the_proof ->
      refuse ppat_loc "what the browser sends has a name on both sides: ~(%s : …). The plain argument is what `access` has proved, %s" txt usage
    | Pparam_val (Nolabel, _, _) | Pparam_newtype _ -> None
  in
  List.filter_map of_param params

let args ~loc (wire : t) = List.fold_right (fun (_, typ) rest -> [%expr Fennec_pulse_sift.Sift.also [%e codec typ] [%e rest]]) wire [%expr Fennec_pulse_sift.Sift.a0]
let values ~loc (wire : t) = List.fold_right (fun (label, _) rest -> [%expr [%e evar ~loc label], [%e rest]]) wire [%expr ()]

let labels_of e = List.filter_map (fun p -> match p.pparam_desc with Pparam_val (Labelled label, _, _) -> Some label | _ -> None) (fst (params_of e))

(* only what [uses] it has a name here, so that nobody is told of one that is not used *)
let pattern ~loc ~uses (wire : t) =
  let of_one label = if List.exists (fun e -> List.mem label (labels_of e)) uses then pvar ~loc label else ppat_any ~loc in
  List.fold_right (fun (label, _) rest -> [%pat? [%p of_one label], [%p rest]]) wire [%pat? ()]

let taking ~loc (wire : t) body =
  match wire with
  | [] -> [%expr fun () -> [%e body]]
  | _ -> List.fold_right (fun (label, _) rest -> pexp_fun ~loc (Labelled label) None (pvar ~loc label) rest) wire body

let known ~name ~source (wire : t) (label, loc) =
  if List.mem_assoc label wire then evar ~loc label
  else if label = "conn" then refuse loc "`%s` has no request, so no ~conn. Who asks is known everywhere, Accounts.me ()" name
  else refuse loc "`%s` asks for ~%s, and `%s` does not. What the browser sends has its name and its type there: `let %s ~(%s : string) …`" name label source source label

let call ?called ~name ~source ~usage ~plain (wire : t) e =
  let loc = Location.none in
  let params, body = params_of e in
  let of_param (args, plain) p =
    match (p.pparam_desc, plain) with
    | Pparam_val (Labelled label, None, _), _ -> ((Labelled label, known ~name ~source wire (label, p.pparam_loc)) :: args, plain)
    | Pparam_val (Nolabel, None, _), value :: rest -> ((Nolabel, value) :: args, rest)
    (* () of a function that wants nothing *)
    | Pparam_val (Nolabel, None, pattern), [] when is_unit pattern -> ((Nolabel, [%expr ()]) :: args, [])
    | Pparam_newtype _, _ -> (args, plain)
    | _ -> refuse p.pparam_loc "`%s` is written %s" name usage
  in
  let args, left = List.fold_left of_param ([], plain) params in
  let args = match (body, left) with Pfunction_cases _, value :: _ -> (Nolabel, value) :: args | _ -> args in
  let left = match body with Pfunction_cases _ when left <> [] -> List.tl left | _ -> left in
  if left <> [] || args = [] then refuse e.pexp_loc "`%s` is written %s" name usage;
  pexp_apply ~loc (evar ~loc (Option.value called ~default:name)) (List.rev args)

(* a name of which one letter is wrong, missing or too much, or stands in front of the one before it *)
let is_a_slip_of known name =
  let n = String.length known and m = String.length name in
  let rest_is i j = n - i = m - j && String.equal (String.sub known i (n - i)) (String.sub name j (m - j)) in
  let rec from i = if i < n && i < m && known.[i] = name.[i] then from (i + 1) else i in
  let i = from 0 in
  name <> known
  && ((i < n && i < m && rest_is (i + 1) (i + 1)) || (i < n && rest_is (i + 1) i) || (i < m && rest_is i (i + 1))
     || (i + 1 < n && i + 1 < m && known.[i] = name.[i + 1] && known.[i + 1] = name.[i] && rest_is (i + 2) (i + 2)))

let refuse_slips ~names str =
  let used = Hashtbl.create 8 in
  let visit =
    object
      inherit Ast_traverse.iter as super
      method! expression e = (match e.pexp_desc with Pexp_ident { txt = Lident name; _ } -> Hashtbl.replace used name () | _ -> ()); super#expression e
    end
  in
  visit#structure str;
  let bound = List.concat_map (fun item -> match item.pstr_desc with Pstr_value (_, vbs) -> List.filter_map (fun vb -> Option.map (fun name -> (name, vb.pvb_loc)) (Fur_ppx_rules.Tree.bound vb.pvb_pat)) vbs | _ -> []) str in
  let missing = List.filter (fun name -> not (List.mem_assoc name bound)) names in
  List.iter
    (fun (name, loc) ->
      if not (Hashtbl.mem used name) then
        match List.find_opt (fun known -> is_a_slip_of known name) missing with
        | Some known -> refuse loc "nothing uses `%s`. Is it `%s`, which this file does not have?" name known
        | None -> ())
    bound

let%test "a slip is one letter" =
  List.for_all (is_a_slip_of "access") [ "acces"; "accesss"; "axcess"; "ccess"; "acecss" ] && not (List.exists (is_a_slip_of "access") [ "access"; "acess_of"; "excel"; "acc" ])
