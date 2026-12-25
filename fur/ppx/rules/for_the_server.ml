open Ppxlib

type part = { function_ : string; argument : string; instead : string }

let only = Names.servers

(* What is called in the end and all that it is given, also by [f @@ x], [x |> f] and [(f x) y]. *)
let rec call e =
  match e.pexp_desc with
  | Pexp_apply ({ pexp_desc = Pexp_ident { txt = Lident "@@"; _ }; _ }, [ (Nolabel, f); last ])
  | Pexp_apply ({ pexp_desc = Pexp_ident { txt = Lident "|>"; _ }; _ }, [ last; (Nolabel, f) ]) ->
    let f, args = call f in
    (f, args @ [ last ])
  | Pexp_apply (f, args) ->
    let f, first = call f in
    (f, first @ args)
  | Pexp_constraint (e, _) -> call e
  | _ -> (e, [])

let part_named parts e =
  match e.pexp_desc with
  | Pexp_ident { txt = Lident name | Ldot (_, name); _ } -> List.find_opt (fun part -> part.function_ = name) parts
  | _ -> None

let calls part e = match call e with _, [] -> false | f, _ -> part_named [ part ] f <> None

(* [Data.Server_only.fn …], however it is written *)
let is_fetcher e =
  match (fst (call e)).pexp_desc with
  | Pexp_ident { txt = Ldot ((Lident "Server_only" | Ldot (_, "Server_only")), "fn"); _ } -> true
  | _ -> false

(* the browser's twin of a [Data.local] or [Data.model_local], and how many arguments stand before the fetcher *)
let twin id =
  match Longident.last_exn id with
  | exception Invalid_argument _ -> None
  | ("local" | "model_local") as name ->
    let own = name ^ "_client" in
    Some ((match id with Ldot (path, _) -> Longident.Ldot (path, own) | _ -> Lident own), if name = "local" then 1 else 2)
  | _ -> None

let is_of_data : Longident.t -> bool = function Ldot ((Lident "Data" | Ldot (_, "Data")), _) -> true | _ -> false

let mark ~parts =
  object
    inherit Ast_traverse.map as super

    method! expression e =
      let f, args = call e in
      let marked =
        match (part_named parts f, f.pexp_desc) with
        | Some part, _ when args <> [] ->
          let of_part = function
            | ((Labelled label | Optional label) as l), v when label = part.argument && not (Names.is_servers v) -> (l, Names.servers v)
            | arg -> arg
          in
          { e with pexp_desc = Pexp_apply (f, List.map of_part args) }
        | _, Pexp_ident ({ txt; _ } as id) -> (
          match twin txt with
          | None -> e
          | Some (twin, before) -> (
            let plain = List.filter_map (function Nolabel, v -> Some v | _ -> None) args in
            let has_fallback = List.mem_assoc (Labelled "fallback") args in
            match List.nth_opt plain before with
            | Some fetcher when is_fetcher fetcher || (is_of_data txt && has_fallback) ->
              let args = List.map (fun (l, v) -> (l, if v == fetcher then Names.servers v else v)) args in
              { e with pexp_desc = Pexp_apply ({ f with pexp_desc = Pexp_ident { id with txt = twin } }, args) }
            | _ -> e))
        | _ -> e
      in
      super#expression marked
  end

(* What is still there after that is a way of writing it that nobody knows here, and would take the server's code along. *)
let refuse_the_rest ~parts =
  object (self)
    inherit Ast_traverse.iter as super

    method! longident_loc { txt; loc } =
      let rec has_it : Longident.t -> bool = function
        | Lident name -> name = "Server_only"
        | Ldot (path, name) -> name = "Server_only" || has_it path
        | Lapply _ -> false
      in
      if has_it txt then
        Location.raise_errorf ~loc
          "fur: this would take the server's code to the browser. Write the fetcher in the call itself, as in `Data.local \"weather\" \
           ~fallback:\"…\" (Data.Server_only.fn (fun () -> …))`"

    method! expression e =
      match (e.pexp_desc, part_named parts e) with
      | _, Some part ->
        Location.raise_errorf ~loc:e.pexp_loc "fur: this would take the server's code to the browser: the ~%s of a `%s`. Write the call directly, as in `%s`"
          part.argument part.function_ part.instead
      | Pexp_apply (f, args), _ when part_named parts f <> None -> List.iter (fun (_, v) -> self#expression v) args
      | _ -> super#expression e
  end

let leave_out ~parts ~always ~others str =
  let copy = Browser_copy.make ~always ~others ((mark ~parts)#structure str) in
  (refuse_the_rest ~parts)#structure copy;
  copy

let shell str =
  let is_mount file = Filename.basename file = "main.mlx" && Filename.(basename (dirname (dirname file))) = "apps" in
  if not (is_mount (Tree.file str)) then str
  else
    let without_it vb =
      let loc = vb.pvb_loc in
      if Tree.binds "template" vb then { vb with pvb_expr = [%expr let _ = [%e Names.servers vb.pvb_expr] in fun _ -> Fur.raw ""] } else vb
    in
    Tree.map_bindings without_it str
