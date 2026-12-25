(* The Mongo query-DSL ppx extensions — the pleasant Mongo sugar; one of the three modules of
   fennec.pulse.sift.ppx.rules. Each expands, under a model's scope (so its [Fields] resolve), to a
   sift.mongo artifact:
     [%q status = "doing" && age > 18]   -> Filter.t  (a Bson selector)
     [%fields a; b; author / name]        -> Projection.t    (a typed projection)
     [%sort age desc; name]               -> Sort.t
     [%set status = "done"]               -> Update.t  (an update modifier)
     [%index unique [ asc email ]]        -> declares an index
   Pure AST -> sift.mongo references, resolved at the consumer (which links fennec.pulse.sift.mongo).
   fur.ppx and the standalone sift.ppx link {!rules} into their single ppx pass. *)

open Ppxlib

(* ---- the [%fields a; b; …] projection extension ---------------------------------------------
   Expands, under the model's scope (so [Fields] resolves), to a Projection.t whose decoder builds an
   OBJECT from the model's field handles — existence + type pulled from the handles (a non-model
   field is an unbound [Fields.x] error right here). Meteor's [{ a: 1, b: 1 }].

   - [a; b]                top-level inclusion → [< a : _; b : _ >]
   - [slice tags 3]        $slice on an array field (list type unchanged)
   - [matched positions]   of an array field only the element that the query has matched ("positions.$"; list type unchanged)
   - [author / name]       DOTTED path into an embedded record → nested object
                           [< author : < name : _ > >]; the wire ships "author.name", navigation
                           goes through the embedded model's re-exported [Fields] submodule. *)

(* one projected entry: the field PATH (OCaml idents, each where it is written, so that one the model
   does not have is marked itself), what the wire adds to it (".$") + the leaf wire VALUE (1 or {$slice: …}) *)
let rec specs_of (e : expression) : (string loc list * string * expression) list =
  let loc = e.pexp_loc in
  let name (id : Longident.t loc) n = { id with txt = n } in
  let rec path_of e =
    match e.pexp_desc with
    | Pexp_ident ({ txt = Lident n; _ } as id) -> [ name id n ]
    | Pexp_apply ({ pexp_desc = Pexp_ident { txt = Lident "/"; _ }; _ }, [ (_, l); (_, r) ]) ->
        path_of l @ path_of r
    | _ -> Location.raise_errorf ~loc:e.pexp_loc "%%fields: a path is field names joined by / (e.g. author / name)"
  in
  match e.pexp_desc with
  | Pexp_sequence (a, b) -> specs_of a @ specs_of b
  | Pexp_construct ({ txt = Lident "()"; _ }, None) -> []
  | Pexp_apply ({ pexp_desc = Pexp_ident { txt = Lident "slice"; _ }; _ }, args) -> (
      match List.map snd args with
      | [ { pexp_desc = Pexp_ident ({ txt = Lident n; _ } as id); _ }; count ] ->
          [ ([ name id n ], "", [%expr Bson.doc [ ("$slice", Bson.Int [%e count]) ]]) ]
      | [ { pexp_desc = Pexp_ident ({ txt = Lident n; _ } as id); _ }; skip; count ] ->
          [ ([ name id n ], "", [%expr Bson.doc [ ("$slice", Bson.array [ Bson.Int [%e skip]; Bson.Int [%e count] ]) ]]) ]
      | _ -> Location.raise_errorf ~loc "%%fields: slice expects `slice field n` or `slice field skip n`")
  | Pexp_apply ({ pexp_desc = Pexp_ident { txt = Lident "matched"; _ }; _ }, args) -> (
      match args with
      | [ (Nolabel, { pexp_desc = Pexp_ident ({ txt = Lident n; _ } as id); _ }) ] -> [ ([ name id n ], ".$", [%expr Bson.Int 1]) ]
      | _ -> Location.raise_errorf ~loc "%%fields: matched expects the name of a list, as in `matched positions`")
  | Pexp_apply ({ pexp_desc = Pexp_ident { txt = Lident "/"; _ }; _ }, _) -> [ (path_of e, "", [%expr Bson.Int 1]) ]
  | Pexp_ident ({ txt = Lident n; _ } as id) -> [ ([ name id n ], "", [%expr Bson.Int 1]) ]
  | _ -> Location.raise_errorf ~loc "%%fields: expected field names, `a / b` paths, `slice field n` or `matched field`"

(** [Task.project [%fields title; author / name] ()] is a typed projection: read only the named fields
    (a nested [a / b] path, [slice comments 5] for the first items of an array, [matched positions] for the one that the query
    has found) instead of whole
    documents — smaller reads, e.g. for a list view. *)
let fields_expander =
  Extension.declare "fields" Extension.Context.expression
    Ast_pattern.(single_expr_payload __)
    (fun ~loc ~path:_ payload ->
      let module B = Ast_builder.Default in
      let written = specs_of payload in
      if written = [] then Location.raise_errorf ~loc "%%fields: at least one field is required";
      let specs = List.map (fun (path, more, value) -> (List.map (fun seg -> seg.txt) path, more, value)) written in
      (match List.filter (fun (_, more, _) -> more <> "") written with
       | _ :: (path, _, _) :: _ -> Location.raise_errorf ~loc:(List.hd path).loc "%%fields: MongoDB takes `matched` for one list only"
       | _ -> ());
      (* where the last segment of a path is written *)
      let place path =
        let rec upto n = function seg :: rest when n > 0 -> seg :: upto (n - 1) rest | _ -> [] in
        let ends_here (p, _, _) =
          let head = upto (List.length path) p in
          if List.map (fun seg -> seg.txt) head = path then Some (List.nth head (List.length head - 1)).loc else None
        in
        Option.value (List.find_map ends_here written) ~default:loc
      in
      (* the Fields module path for a prefix of segments: Fields, Fields.<Cap s0>, … *)
      let mod_of prefix =
        List.fold_left (fun acc s -> Ldot (acc, String.capitalize_ascii s)) (Lident "Fields") prefix
      in
      let handle prefix seg =
        let loc = place (prefix @ [ seg ]) in
        B.pexp_ident ~loc { txt = Ldot (mod_of prefix, seg); loc }
      in
      (* the dotted wire key for a path: field_name of each segment's handle, joined by "." *)
      let rec wire_key acc_prefix = function
        | [] -> [%expr ""]
        | [ seg ] -> [%expr Sift.field_name [%e handle acc_prefix seg]]
        | seg :: rest ->
            [%expr Sift.field_name [%e handle acc_prefix seg] ^ "." ^ [%e wire_key (acc_prefix @ [ seg ]) rest]]
      in
      let includes = List.map (fun (p, more, v) -> [%expr ([%e if more = "" then wire_key [] p else [%expr [%e wire_key [] p] ^ [%e B.estring ~loc more]]], [%e v])]) specs in
      (* _id is shipped by default; suppress it unless a TOP-LEVEL field maps to wire "_id" *)
      let any_is_id =
        List.fold_right
          (fun (p, _, _) acc -> match p with [ seg ] -> [%expr Sift.field_name [%e handle [] seg] = "_id" || [%e acc]] | _ -> acc)
          specs [%expr false]
      in
      let fields_list =
        [%expr
          let incs = [%e B.elist ~loc includes] in
          if [%e any_is_id] then incs else ("_id", Bson.Int 0) :: incs]
      in
      (* the result object + recursive decode: group paths by head; a leaf head decodes its handle,
         a branch head extracts its subdoc and recurses through the embedded Fields submodule *)
      let paths = List.map (fun (path, _, _) -> path) specs in
      let rec build (prefix : string list) (doc : expression) (depth : int) (items : string list list) : expression =
        (* ordered-unique heads *)
        let heads =
          List.fold_left (fun acc p -> match p with h :: _ when not (List.mem h acc) -> acc @ [ h ] | _ -> acc) [] items
        in
        let classify h =
          let leaf = List.exists (function [ x ] -> x = h | _ -> false) items in
          let tails = List.filter_map (function x :: (_ :: _ as t) when x = h -> Some t | _ -> None) items in
          if leaf && tails <> [] then
            Location.raise_errorf ~loc "%%fields: %s is taken both whole and by sub-path" h;
          if leaf then `Leaf else `Branch tails
        in
        let var h = "__p" ^ string_of_int depth ^ "_" ^ h in
        let obj =
          B.pexp_object ~loc
            (B.class_structure ~self:(B.ppat_any ~loc)
               ~fields:(List.map (fun h -> B.pcf_method ~loc ({ txt = h; loc }, Public, Cfk_concrete (Fresh, B.evar ~loc (var h)))) heads))
        in
        List.fold_right
          (fun h acc ->
            let decode_h =
              match classify h with
              | `Leaf -> [%expr Sift.field_get [%e handle prefix h] [%e doc]]
              | `Branch tails ->
                  let sub = "__sub" ^ string_of_int depth ^ "_" ^ h in
                  [%expr
                    match Bson.get [%e doc] (Sift.field_name [%e handle prefix h]) with
                    | None -> Error [ Sift.err ~code:"required" [ [%e B.estring ~loc h] ] "is required" ]
                    | Some [%p B.pvar ~loc sub] ->
                        [%e build (prefix @ [ h ]) (B.evar ~loc sub) (depth + 1) tails]]
            in
            [%expr match [%e decode_h] with Error __e -> Error __e | Ok [%p B.pvar ~loc (var h)] -> [%e acc]])
          heads [%expr Ok [%e obj]]
      in
      let decode_body = build [] [%expr __d] 0 paths
      in
      [%expr Projection.v ~fields:[%e fields_list] ~decode:(fun __d -> [%e decode_body])])

(* ---- [%q …] / [%sort …] / [%set …] — write queries as expressions, not API calls -------------
   Resolved against the model's [Fields] in scope (open Task, or Task.(…)). A bare ident is a field
   (Fields.x); record-access [a.b] is a dotted path (Sift.dot, navigating the embedded Fields).
   Everything expands to the typed Filter/Sort/M calls, so a wrong field/value is still a compile error —
   only the noise is gone. Richer matchers/modifiers (regex/has/inc/push) use Filter/M directly. *)

(* a field path expression (bare ident or a.b.c record-access) → the handle, dotted via Sift.dot. Each
   name keeps its place: one that the model does not have is marked itself, not the whole query *)
let field_handle e =
  let module B = Ast_builder.Default in
  let rec segs_of e =
    match e.pexp_desc with
    | Pexp_ident { txt = Lident n; loc } -> [ (n, loc) ]
    | Pexp_field (inner, { txt = Lident n; loc }) -> segs_of inner @ [ (n, loc) ]
    | _ -> Location.raise_errorf ~loc:e.pexp_loc "expected a field name or a.b path"
  in
  let loc = e.pexp_loc in
  let rec chain modp = function
    | [ (s, loc) ] -> B.pexp_ident ~loc { txt = Ldot (modp, s); loc }
    | seg :: rest -> [%expr Sift.dot [%e chain modp [ seg ]] [%e chain (Ldot (modp, String.capitalize_ascii (fst seg))) rest]]
    | [] -> assert false (* unreachable: segs_of always yields ≥ 1 segment *)
  in
  chain (Lident "Fields") (segs_of e)

(** [Order.where [%q status = Paid && total >= 100]] is a typed query: filter and find documents by
    field — checked against the record's fields at compile time (a typo is a type error, not an empty
    result). For [where], [find_one], [count], [find] and a publication's [~where]. The grammar:
    [f = v] / [<>] / [<] / [<=] / [>] / [>=]; [List.mem f vs] (f is one of vs); [has f v] (an array field
    holds v); [contains f typed] (a search for what somebody typed, whatever the case); [f =~ "re"] (a string
    field matches a pattern); [not q]; [q && q]; [q || q]; [true]; [false]. *)
let q_expander =
  Extension.declare "q" Extension.Context.expression Ast_pattern.(single_expr_payload __)
    (fun ~loc ~path:_ e ->
      let cmp = function
        | "=" -> Some [%expr Filter.eq] | "<>" -> Some [%expr Filter.ne] | "<" -> Some [%expr Filter.lt]
        | "<=" -> Some [%expr Filter.lte] | ">" -> Some [%expr Filter.gt] | ">=" -> Some [%expr Filter.gte] | _ -> None
      in
      let rec q_of e =
        match e.pexp_desc with
        | Pexp_construct ({ txt = Lident "true"; _ }, None) -> [%expr Filter.all []]
        | Pexp_construct ({ txt = Lident "false"; _ }, None) -> [%expr Filter.none]
        | Pexp_apply ({ pexp_desc = Pexp_ident { txt = Lident "&&"; _ }; _ }, [ (_, l); (_, r) ]) ->
            [%expr Filter.all [ [%e q_of l]; [%e q_of r] ]]
        | Pexp_apply ({ pexp_desc = Pexp_ident { txt = Lident "||"; _ }; _ }, [ (_, l); (_, r) ]) ->
            [%expr Filter.any [ [%e q_of l]; [%e q_of r] ]]
        | Pexp_apply ({ pexp_desc = Pexp_ident { txt = Lident op; _ }; _ }, [ (_, l); (_, r) ]) when cmp op <> None ->
            [%expr [%e Option.get (cmp op)] [%e field_handle l] [%e r]]
        | Pexp_apply ({ pexp_desc = Pexp_ident { txt = Ldot (Lident "List", "mem"); _ }; _ }, [ (_, f); (_, vs) ]) ->
            [%expr Filter.in_ [%e field_handle f] [%e vs]]
        | Pexp_apply ({ pexp_desc = Pexp_ident { txt = Lident "has"; _ }; _ }, [ (_, f); (_, v) ]) ->
            [%expr Filter.has [%e field_handle f] [%e v]]
        | Pexp_apply ({ pexp_desc = Pexp_ident { txt = Lident "contains"; _ }; _ }, [ (_, f); (_, typed) ]) ->
            [%expr Filter.contains [%e field_handle f] [%e typed]]
        | Pexp_apply ({ pexp_desc = Pexp_ident { txt = Lident "=~"; _ }; _ }, [ (_, f); (_, re) ]) ->
            [%expr Filter.regex [%e field_handle f] [%e re]]
        | Pexp_apply ({ pexp_desc = Pexp_ident { txt = Lident "not"; _ }; _ }, [ (_, inner) ]) ->
            [%expr Filter.not_ [%e q_of inner]]
        | _ ->
            Location.raise_errorf ~loc:e.pexp_loc
              "%%q: use f = v (<> < <= > >=), List.mem f vs, has f v, contains f typed, f =~ \"re\", not q, q && q, q || q, true, false"
      in
      [%expr [ [%e q_of e] ]])

(** [Message.find ~sort:[%sort at desc, id desc] ()] is a typed sort order: order results by fields,
    ascending (the default) or descending, several keys as a tuple — for queries, publications and
    reactive finds. *)
let sort_expander =
  Extension.declare "sort" Extension.Context.expression Ast_pattern.(single_expr_payload __)
    (fun ~loc ~path:_ e ->
      let key e =
        match e.pexp_desc with
        | Pexp_apply (f, [ (_, { pexp_desc = Pexp_ident { txt = Lident dir; _ }; _ }) ]) ->
            let h = field_handle f in
            (match dir with
             | "asc" -> [%expr Sort.asc [%e h]] | "desc" -> [%expr Sort.desc [%e h]]
             | _ -> Location.raise_errorf ~loc:e.pexp_loc "%%sort: direction must be asc or desc")
        | _ -> [%expr Sort.asc [%e field_handle e]]
      in
      let keys = match e.pexp_desc with Pexp_tuple es -> List.map key es | _ -> [ key e ] in
      [%expr Sort.by [%e Ast_builder.Default.elist ~loc keys]])

(* [%index unique email; title; desc created; unique (team, slug)] — declares the model's indexes,
   reading bare field names (resolved against Fields in scope, like the other DSLs). A bare field is
   an ascending single-key index; [unique x] marks it unique; [desc x] descends; a TUPLE is a
   compound key; [columns (…)] has these fields side by side. Expands to [Def.index collection [ … ]] —
   no Def/Index/asc/Fields tokens visible. *)
(** [let () = [%index unique email; desc created; unique (team, slug)]] declares a collection's
    database indexes next to its record: a bare field is ascending, [desc] descends, [author.email] is a field of an embedded
    record or of those in a list, a tuple is a compound key. [unique] enforces uniqueness (a duplicate insert fails, and any
    number may be without a value in an option or a list). Created at boot — speeds up the queries that filter or sort on
    those fields. [columns (source, at, ms)] is for charts: sums and averages by group that ask for nothing else read these
    fields side by side and nothing else of a record. *)
let index_expander =
  Extension.declare "index" Extension.Context.expression Ast_pattern.(single_expr_payload __)
    (fun ~loc ~path:_ e ->
      let module B = Ast_builder.Default in
      let key e =
        (* one key of an index → Index.asc/desc Fields.f *)
        match e.pexp_desc with
        | Pexp_ident _ | Pexp_field _ -> [%expr Index.asc [%e field_handle e]]
        | Pexp_apply ({ pexp_desc = Pexp_ident { txt = Lident "desc"; _ }; _ }, [ (_, f) ]) ->
            [%expr Index.desc [%e field_handle f]]
        | _ -> Location.raise_errorf ~loc:e.pexp_loc "%%index: a key is a field (email, or author.email of an embedded record) or `desc field`"
      in
      let column e =
        match e.pexp_desc with
        | Pexp_ident _ | Pexp_field _ -> key e
        | _ -> Location.raise_errorf ~loc:e.pexp_loc "%%index: the columns are fields, as in `columns (source, at, visitor.country)`"
      in
      let body e =
        (* the index's key(s): a tuple is a compound key, otherwise a single key *)
        match e.pexp_desc with
        | Pexp_tuple es -> [%expr Index.compound [%e B.elist ~loc (List.map key es)]]
        | _ -> key e
      in
      let one e =
        match e.pexp_desc with
        | Pexp_apply ({ pexp_desc = Pexp_ident { txt = Lident "unique"; _ }; _ }, [ (_, inner) ]) ->
            [%expr Index.unique [%e body inner]]
        | Pexp_apply ({ pexp_desc = Pexp_ident { txt = Lident "columns"; _ }; _ }, [ (_, inner) ]) ->
            let fields = match inner.pexp_desc with Pexp_tuple es -> es | _ -> [ inner ] in
            [%expr Index.columns [%e B.elist ~loc (List.map column fields)]]
        | _ -> body e
      in
      let rec items e = match e.pexp_desc with Pexp_sequence (a, b) -> items a @ items b | _ -> [ one e ] in
      [%expr Def.index collection [%e B.elist ~loc (items e)]])

(** [Pulse.update Order.collection ~where:[%q id = oid] [%set status = Shipped; tracking = t]] is a
    typed update: assign fields in place ($set) on the matching documents without rewriting them whole;
    for inc/push/… use [Update] directly. *)
let set_expander =
  Extension.declare "set" Extension.Context.expression Ast_pattern.(single_expr_payload __)
    (fun ~loc ~path:_ e ->
      let one e =
        match e.pexp_desc with
        | Pexp_apply ({ pexp_desc = Pexp_ident { txt = Lident "="; _ }; _ }, [ (_, l); (_, r) ]) ->
            [%expr Update.set [%e field_handle l] [%e r]]
        | _ -> Location.raise_errorf ~loc:e.pexp_loc "%%set: each clause is `field = value`; for inc/push/… use Update"
      in
      let rec assigns e = match e.pexp_desc with Pexp_sequence (a, b) -> assigns a @ assigns b | _ -> [ one e ] in
      [%expr Update.all [%e Ast_builder.Default.elist ~loc (assigns e)]])

(* exposed for composition into a SINGLE driver: fur.ppx (mlx components) and the thin standalone
   both fold these into their own [register_transformation ~rules], so a file pays ONE ppx process
   for mlx + tests + the collection deriver + projections + query/sort/set DSLs. *)
let rules =
  List.map Context_free.Rule.extension
    [ fields_expander; q_expander; sort_expander; set_expander; index_expander ]
