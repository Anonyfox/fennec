(* The [@@deriving model] codec/Fields deriver — one of the three modules of
   fennec.pulse.sift.ppx.rules (with {!Sift_mongo_ppx_rules} the query DSL and {!Collection_deriver} the
   collection tail). A plain rules lib (NOT a ppx_rewriter); fur.ppx and the standalone sift.ppx register
   it in their one ppx pass. Owns NO semantics beyond "the hand-written builder form".

   [@@deriving model] — generates, for a plain record type t:
     module Fields = struct let <f> = Sift.req/opt/opt_list/doc_id … end
     let codec      = Sift.(seal (record (fun … -> {…}) |> field Fields.f (fun x -> x.f) |> …))
   Conventions (annotation-free common case): a field named id/_id is the _id (doc_id); a TRAILING
   UNDERSCORE is an OCaml keyword escape, stripped for the wire key (done_ -> "done"); 'a option ->
   opt (absent/null = None, None omits the key); 'a list -> opt_list (absent = []). Deviations:
   [@key "wire"] overrides the wire key; [@default v] is what an absent field is read as; [@check fn]
   wraps the field codec. Plus the inline validation attributes ([@non_empty] [@max_len 200]
   [@one_of …] …). Any other attribute is a mistake that is told ({!check_attributes}). The exported
   {!model_core} is what fennec's [collection] deriver reuses before adding its Mongo/store tail. *)

open Ppxlib

let strip_keyword_escape s =
  if String.length s > 1 && s.[String.length s - 1] = '_' then String.sub s 0 (String.length s - 1) else s

(** [author_id : string; [@key "authorId"]] stores the field under a different wire key (the JSON /
    database name) than its OCaml name — rename a field in the database without renaming it in code. A
    field called [id] is the document's [_id]; [id : string; [@key "id"]] is the plain key ["id"] of some
    other JSON. *)
let key_attr =
  Attribute.declare "key" Attribute.Context.label_declaration
    Ast_pattern.(single_expr_payload (estring __))
    (fun s -> s)

(** [rank : int; [@default 1]] is what the field is read as where a document does not have it: a new
    field for a model whose collection has documents already. Queries go by it, too: [[%q rank = 1]]
    finds the older documents. Without it they are not read at all, since a field that is needed is not
    there. (An option has [None] for that, and a list [[]].) *)
let default_attr =
  Attribute.declare "sift.default" Attribute.Context.label_declaration Ast_pattern.(single_expr_payload __) (fun e -> e)

(* an expression payload, optionally paired with the app's own message: [e] or [(e, "msg")] *)
let with_msg () =
  Ast_pattern.(
    alt
      (single_expr_payload (pexp_tuple (__ ^:: estring __ ^:: nil)) |> map2 ~f:(fun e m -> (e, Some m)))
      (single_expr_payload __ |> map1 ~f:(fun e -> (e, None))))

(** [quantity : int; [@check ((fun n -> n mod 6 = 0), "comes in sixes")]] adds a custom validation rule to
    a field: a predicate, and the app's own error message (or [[@check fun n -> n mod 6 = 0]] without
    one). One for each field, beside the other attributes. *)
let check_attr = Attribute.declare "check" Attribute.Context.label_declaration (with_msg ()) (fun x -> x)

(* ---- validation attributes: the catalog inline on the record, so there is ONE model form -------
   Each present attribute wraps the field's base codec with its combinator. No-payload flags
   ([@non_empty] [@email] …), int payloads ([@max_len 140]), and expression payloads ([@one_of …]
   [@min 1]). Numeric bounds pick min_i/min_f by the field's base type. *)
let lc = Attribute.Context.label_declaration

(* each validation attribute may carry the app's own error message for the violation (Sift's [?msg]):
   a flag takes an optional string ([@non_empty] / [@non_empty "msg"]); a sized one an int or an
   (int, "msg") pair ([@max_len 120] / [@max_len (120, "msg")]); an expression one [e] or [(e, "msg")]
   ([@one_of (["a"; "b"], "Pick one")]). The error's code stays the machine one. *)
let flag name =
  Attribute.declare name lc
    Ast_pattern.(alt (pstr nil |> map0 ~f:None) (single_expr_payload (estring __) |> map1 ~f:(fun m -> Some m)))
    (fun m -> m)
let inta name =
  Attribute.declare name lc
    Ast_pattern.(
      alt
        (single_expr_payload (pexp_tuple (eint __ ^:: estring __ ^:: nil)) |> map2 ~f:(fun n m -> (n, Some m)))
        (single_expr_payload (eint __) |> map1 ~f:(fun n -> (n, None))))
    (fun x -> x)
let expra name = Attribute.declare name lc (with_msg ()) (fun x -> x)

(** [title : string; [@non_empty "Give it a title"]] validates a required field: an empty string is
    rejected. The string is optional — the app's own error message for the field, what a form shows
    instead of the generic one; every validation attribute takes one ([[@max_len (120, "Keep it short")]],
    [[@one_of (["a"; "b"], "Pick one")]], [[@min (1, "At least one")]]). *)
let a_non_empty = flag "non_empty"

(** [email : string; [@email]] validates an email address field. *)
let a_email = flag "email"

(** [homepage : string; [@url]] validates a URL / link field. *)
let a_url = flag "url"

(** [slug : string; [@slug]] validates a URL slug: lowercase letters, digits and dashes. *)
let a_slug = flag "slug"

(** [name : string; [@trim]] trims surrounding whitespace from the value before it is validated or
    stored. *)
let a_trim = flag "trim"

(** [handle : string; [@lowercase]] normalizes the value to lowercase. *)
let a_lowercase = flag "lowercase"

(** [price : int; [@positive]] validates a number greater than zero. *)
let a_positive = flag "positive"

(** [password : string; [@min_len 8]] validates a minimum string length; [[@min_len (8, "msg")]] with
    the app's own error message. *)
let a_min_len = inta "min_len"

(** [text : string; [@max_len 500]] validates a maximum string length; [[@max_len (500, "Keep it under
    500 characters")]] with the app's own error message. *)
let a_max_len = inta "max_len"

(** [plan : string; [@one_of [ "free"; "pro" ]]] validates the value is one of a fixed set of allowed
    values; [[@one_of ([ "free"; "pro" ], "Pick a plan")]] with the app's own error message. *)
let a_one_of = expra "one_of"

(** [code : string; [@matches "^[A-Z]{3}-[0-9]+$"]] validates the value against a regular expression
    (a pattern). *)
let a_matches = expra "matches"

(** [quantity : int; [@min 1]] validates a lower numeric bound (int or float); with [[@max]], a number
    range. *)
let a_min = expra "min"

(** [rating : float; [@max 5.]] validates an upper numeric bound (int or float); with [[@min]], a number
    range. *)
let a_max = expra "max"

(** [facts : string list; [@min_items 1] [@max_items 3]] bounds how many items a list holds; the other
    attributes on a list field ([@max_len 90], [@non_empty], …) check EACH item.
    [[@min_items (1, "Enter at least one fact")]] with the app's own error message. *)
let a_min_items = inta "min_items"

(** [facts : string list; [@max_items 3]] — at most this many items (see {!a_min_items}). *)
let a_max_items = inta "max_items"

(** [tags : string list; [@unique_items]] — no item twice. *)
let a_unique_items = flag "unique_items"

let rules_of_an_item =
  Attribute.
    [ name a_trim; name a_lowercase; name a_non_empty; name a_min_len; name a_max_len; name a_email; name a_url; name a_slug;
      name a_one_of; name a_matches; name a_positive; name a_min; name a_max; name check_attr ]

let rules_of_a_list = Attribute.[ name a_min_items; name a_max_items; name a_unique_items ]
let of_a_field = Attribute.[ name key_attr; name default_attr ] @ rules_of_an_item @ rules_of_a_list
let short name = List.hd (List.rev (String.split_on_char '.' name)) (* "sift.default" is written [@default] *)

(* The compiler says nothing of an attribute that nobody reads: [@unique] beside a field would leave the doubles in, and [@max_length]
   the long texts. So each has to be one of these, or one of the compiler's own, or to say itself whose it is, [@yojson.key]. Beside
   another deriver it may be one of that. *)
let check_attributes ?(at = "@") (td : type_declaration) ~of_ known attributes =
  let derivers =
    List.concat_map
      (fun a ->
        match a.attr_payload with
        | PStr [ { pstr_desc = Pstr_eval ({ pexp_desc = Pexp_tuple several; _ }, _); _ } ] when a.attr_name.txt = "deriving" -> several
        | PStr [ { pstr_desc = Pstr_eval (one, _); _ } ] when a.attr_name.txt = "deriving" -> [ one ]
        | _ -> [])
      td.ptype_attributes
  in
  let known = List.map short known in
  let of_the_compiler = [ "doc"; "deprecated"; "alert"; "warning"; "warnerror"; "atomic"; "deprecated_mutable" ] in
  List.iter
    (fun a ->
      let name = a.attr_name.txt in
      if List.length derivers < 2 && not (String.contains name '.' || List.mem name known || List.mem name of_the_compiler) then
        Location.raise_errorf ~loc:a.attr_loc "fennec.model: there is no [%s%s] for %s.%s%s" at name of_
          (if known = [] then "" else " There are " ^ String.concat ", " (List.map (Printf.sprintf "[@%s]") known) ^ ".")
          (if List.mem name [ "unique"; "index"; "indexed" ] then
             " An index is declared after the type: let () = [%index name] or [%index unique name]."
           else ""))
    attributes

let check_model td labels =
  let rec inside ct = ct.ptyp_attributes @ (match ct.ptyp_desc with Ptyp_constr (_, args) -> List.concat_map inside args | _ -> []) in
  check_attributes td ~at:"@@" ~of_:"a model" [] (List.filter (fun a -> a.attr_name.txt <> "deriving") td.ptype_attributes);
  List.iter
    (fun ld ->
      check_attributes td ~of_:"a type inside a model: it belongs to the field, after the whole type" [] (inside ld.pld_type);
      check_attributes td ~of_:"a field of a model" of_a_field ld.pld_attributes)
    labels

(* the list-level wrapper chain (applied to the whole [Sift.list item], after the per-item chain) *)
let list_validators ~loc (ld : label_declaration) : (expression -> expression) list =
  let opt a f = match Attribute.get a ld with Some v -> [ f v ] | None -> [] in
  let app f ?msg args c =
    let open Ast_builder.Default in
    let msg = match msg with Some m -> [ (Labelled "msg", estring ~loc m) ] | None -> [] in
    pexp_apply ~loc f (msg @ List.map (fun a -> (Nolabel, a)) (args @ [ c ]))
  in
  let int n = Ast_builder.Default.eint ~loc n in
  List.concat
    [ opt a_min_items (fun (n, msg) c -> app [%expr Sift.min_items] ?msg [ int n ] c);
      opt a_max_items (fun (n, msg) c -> app [%expr Sift.max_items] ?msg [ int n ] c);
      opt a_unique_items (fun msg c -> app [%expr Sift.unique_items] ?msg [] c) ]

(* unwrap list/option to the leaf scalar kind, for numeric-bound combinator choice *)
let rec base_kind (ct : core_type) =
  match ct.ptyp_desc with
  | Ptyp_constr ({ txt = Lident "string"; _ }, []) -> `Str
  | Ptyp_constr ({ txt = Lident "int"; _ }, []) -> `Int
  | Ptyp_constr ({ txt = Lident "float"; _ }, []) -> `Float
  | Ptyp_constr ({ txt = Lident ("list" | "option"); _ }, [ el ]) -> base_kind el
  | _ -> `Other

(* the ordered wrapper chain a field's validation attributes contribute (innermost first) *)
let validators ~loc (ld : label_declaration) : (expression -> expression) list =
  let kind = base_kind ld.pld_type in
  let opt a f = match Attribute.get a ld with Some v -> [ f v ] | None -> [] in
  let num_bound which =
    match kind with
    | `Int -> if which = `Min then [%expr Sift.min_i] else [%expr Sift.max_i]
    | _ -> if which = `Min then [%expr Sift.min_f] else [%expr Sift.max_f]
  in
  (* [f ?msg args… c]: the combinator applied with the attribute's own message, when it has one *)
  let app f ?msg args c =
    let open Ast_builder.Default in
    let msg = match msg with Some m -> [ (Labelled "msg", estring ~loc m) ] | None -> [] in
    pexp_apply ~loc f (msg @ List.map (fun a -> (Nolabel, a)) (args @ [ c ]))
  in
  let int n = Ast_builder.Default.eint ~loc n in
  List.concat
    [ opt a_trim (fun _ c -> [%expr Sift.trim [%e c]]);
      opt a_lowercase (fun _ c -> [%expr Sift.lowercase [%e c]]);
      opt a_non_empty (fun msg c -> app [%expr Sift.non_empty] ?msg [] c);
      opt a_min_len (fun (n, msg) c -> app [%expr Sift.min_len] ?msg [ int n ] c);
      opt a_max_len (fun (n, msg) c -> app [%expr Sift.max_len] ?msg [ int n ] c);
      opt a_email (fun msg c -> app [%expr Sift.email] ?msg [] c);
      opt a_url (fun msg c -> app [%expr Sift.url] ?msg [] c);
      opt a_slug (fun msg c -> app [%expr Sift.slug] ?msg [] c);
      opt a_one_of (fun (e, msg) c -> app [%expr Sift.one_of] ?msg [ e ] c);
      opt a_matches (fun (e, msg) c -> app [%expr Sift.pattern] ?msg [ e ] c);
      opt a_positive (fun msg c -> match kind with `Int -> app [%expr Sift.positive_i] ?msg [] c | _ -> app [%expr Sift.positive] ?msg [] c);
      opt a_min (fun (e, msg) c -> app (num_bound `Min) ?msg [ e ] c);
      opt a_max (fun (e, msg) c -> app (num_bound `Max) ?msg [ e ] c);
      opt check_attr (fun (e, msg) c -> app [%expr Sift.check] ?msg [ e ] c) ]

(* the codec expression for a core type that is no list and no option *)
let base_codec ~loc (ct : core_type) : expression option =
  match ct.ptyp_desc with
  | Ptyp_constr ({ txt = Lident "string"; _ }, []) -> Some [%expr Sift.string]
  | Ptyp_constr ({ txt = Lident "int"; _ }, []) -> Some [%expr Sift.int]
  | Ptyp_constr ({ txt = Lident "float"; _ }, []) -> Some [%expr Sift.float]
  | Ptyp_constr ({ txt = Lident "bool"; _ }, []) -> Some [%expr Sift.bool]
  | Ptyp_constr ({ txt = Lident "int64"; _ }, []) -> Some [%expr Sift.date]
  | Ptyp_constr ({ txt = Ldot (Lident "Bson", "t"); _ }, []) -> Some [%expr Sift.bson]
  (* an embedded model: a field typed [M.t] (M a derived record or enum) → its codec is [M.codec] *)
  | Ptyp_constr ({ txt = Ldot (m, "t"); _ }, []) when m <> Lident "Bson" ->
      Some (Ast_builder.Default.pexp_ident ~loc { txt = Ldot (m, "codec"); loc })
  (* a derived enum in scope: a field typed [status] (with [type status = … [@@deriving model]]) →
     [status_codec] *)
  | Ptyp_constr ({ txt = Lident name; _ }, []) -> Some (Ast_builder.Default.evar ~loc (name ^ "_codec"))
  (* another module's derived enum: a field typed [Listing.region] → [Listing.region_codec] (a form
     model reusing the collection's closed sets, so the select's values ARE the wire names) *)
  | Ptyp_constr ({ txt = Ldot (m, name); _ }, []) -> Some (Ast_builder.Default.pexp_ident ~loc { txt = Ldot (m, name ^ "_codec"); loc })
  | _ -> None

(* the embedded model's module (for [M.t], [M.t list], [M.t option]) — drives Fields re-export
   so dotted-path projections can navigate into it *)
let rec embedded_of (ct : core_type) : longident option =
  match ct.ptyp_desc with
  | Ptyp_constr ({ txt = Ldot (m, "t"); _ }, []) when m <> Lident "Bson" -> Some m
  | Ptyp_constr ({ txt = Lident ("list" | "option"); _ }, [ el ]) -> embedded_of el
  | _ -> None

let field_spec ~loc (ld : label_declaration) : expression =
  let fname = ld.pld_name.txt in
  let refuse what = Location.raise_errorf ~loc:ld.pld_loc "fennec.model: %s" what in
  let given = Attribute.get key_attr ld in
  let wire = match given with Some k -> k | None -> strip_keyword_escape fname in
  let is_list = match ld.pld_type.ptyp_desc with Ptyp_constr ({ txt = Lident "list"; _ }, _) -> true | _ -> false in
  let is_option = match ld.pld_type.ptyp_desc with Ptyp_constr ({ txt = Lident "option"; _ }, _) -> true | _ -> false in
  (* The field's rules are for what is innermost: for each item of a list, and for each number of a list of lists. *)
  let rec codec ct =
    match (ct.ptyp_desc, base_codec ~loc ct) with
    | Ptyp_constr ({ txt = Lident "list"; _ }, [ el ]), _ -> [%expr Sift.list [%e codec el]]
    | Ptyp_constr ({ txt = Lident "option"; _ }, [ el ]), _ -> [%expr Sift.option [%e codec el]]
    | _, Some base -> List.fold_left (fun acc wrap -> wrap acc) base (validators ~loc ld)
    | _, None ->
        Location.raise_errorf ~loc:ld.pld_loc
          "fennec.collection: unsupported field type for %s (primitives, lists and options of those, an \
           embedded M.t whose module M also derives model, or an enum [type x = A | B \
           [@@deriving model]] in scope or as M.x — else use the hand-written builder)"
          fname
  in
  let base = codec (match ld.pld_type.ptyp_desc with Ptyp_constr ({ txt = Lident ("list" | "option"); _ }, [ el ]) -> el | _ -> ld.pld_type) in
  let list_checks = if is_list then list_validators ~loc ld else [] in
  let has names = List.exists (fun a -> List.mem a.attr_name.txt (List.map short names)) ld.pld_attributes in
  if (not is_list) && has rules_of_a_list then refuse ("[@min_items], [@max_items] and [@unique_items] are for a list, and " ^ fname ^ " is none");
  let is_id = (fname = "id" || fname = "_id") && (given = None || (given = Some "_id" && base_kind ld.pld_type = `Str)) && not (is_list || is_option) in
  let w = Ast_builder.Default.estring ~loc wire in
  match Attribute.get default_attr ld with
  | _ when is_id ->
      if has (Attribute.name default_attr :: rules_of_an_item) then refuse (fname ^ " is the _id of the document, which has no default and no rules of its own");
      [%expr Sift.doc_id]
  | Some _ when is_option -> refuse (fname ^ " is an option: without a value it is None, and not a default")
  | None when is_option -> [%expr Sift.opt [%e w] [%e base]]
  | None when is_list && list_checks = [] -> [%expr Sift.opt_list [%e w] [%e base]]
  | default when is_list ->
      (* bounded: the whole list is checked — an absent one is [] and must meet the bounds too *)
      let whole = List.fold_left (fun acc wrap -> wrap acc) [%expr Sift.list [%e base]] list_checks in
      [%expr Sift.dft [%e w] [%e whole] [%e Option.value default ~default:[%expr []]]]
  | Some default -> [%expr Sift.dft [%e w] [%e base] [%e default]]
  | None -> [%expr Sift.req [%e w] [%e base]]

(* the SHARED core both derivers emit: [module Fields = …] (typed handles + embedded re-exports) and
   [let codec = …] (the validating builder). DB-agnostic — references only [Sift]. *)
let model_core ~loc (td : type_declaration) (labels : label_declaration list) : structure =
  let module B = Ast_builder.Default in
  check_model td labels;
  (* module Fields = struct
       let f = <spec> …                         (* one handle per field *)
       module <Cap g> = M.Fields …              (* per EMBEDDED field g : M.t — path navigation *)
     end
     The re-export submodule is named after the FIELD (capitalised), not the type, so two fields of
     the same embedded type get distinct paths (e.g. [author] / [reviewer] both [Person.t]). *)
  let field_items =
    List.concat_map
      (fun ld ->
        let handle = [%stri let [%p B.pvar ~loc ld.pld_name.txt] = [%e field_spec ~loc ld]] in
        match embedded_of ld.pld_type with
        | None -> [ handle ]
        | Some m ->
            let sub =
              B.pstr_module ~loc
                (B.module_binding ~loc
                   ~name:{ txt = Some (String.capitalize_ascii ld.pld_name.txt); loc }
                   ~expr:(B.pmod_ident ~loc { txt = Ldot (m, "Fields"); loc }))
            in
            [ handle; sub ])
      labels
  in
  let fields_mod =
    B.pstr_module ~loc
      (B.module_binding ~loc ~name:{ txt = Some "Fields"; loc } ~expr:(B.pmod_structure ~loc field_items))
  in
  (* record (fun a b … -> { a; b; … }) *)
  let make =
    List.fold_right
      (fun ld acc -> B.pexp_fun ~loc Nolabel None (B.pvar ~loc ld.pld_name.txt) acc)
      labels
      (B.pexp_record ~loc
         (List.map (fun ld -> ({ txt = Lident ld.pld_name.txt; loc }, B.evar ~loc ld.pld_name.txt)) labels)
         None)
  in
  let builder =
    List.fold_left
      (fun acc ld ->
        let get =
          B.pexp_fun ~loc Nolabel None (B.pvar ~loc "x")
            (B.pexp_field ~loc (B.evar ~loc "x") { txt = Lident ld.pld_name.txt; loc })
        in
        let f = B.pexp_ident ~loc { txt = Ldot (Lident "Fields", ld.pld_name.txt); loc } in
        [%expr [%e acc] |> Sift.field [%e f] [%e get]])
      [%expr Sift.record [%e make]] labels
  in
  (* K4 STAGING: for arity 1..8 emit [Sift.objN Fields.f1 … ~make ~split] — a DIRECT decoder (read all
     fields then construct in one application, no applicative currying), byte-identical to the builder.
     A wider record falls back to [Sift.seal builder]. Same one ppx pass — this is just better output
     from the deriver that already runs. *)
  let n = List.length labels in
  let codec_expr =
    if n >= 1 && n <= 8 then (
      let objn = B.pexp_ident ~loc { txt = Ldot (Lident "Sift", Printf.sprintf "obj%d" n); loc } in
      let field_args = List.map (fun ld -> (Nolabel, B.pexp_ident ~loc { txt = Ldot (Lident "Fields", ld.pld_name.txt); loc })) labels in
      let proj ld = B.pexp_field ~loc (B.evar ~loc "x") { txt = Lident ld.pld_name.txt; loc } in
      let split_body = match labels with [ ld ] -> proj ld | _ -> B.pexp_tuple ~loc (List.map proj labels) in
      let split = B.pexp_fun ~loc Nolabel None (B.pvar ~loc "x") split_body in
      B.pexp_apply ~loc objn (field_args @ [ (Labelled "make", make); (Labelled "split", split) ]))
    else [%expr Sift.seal [%e builder]]
  in
  let codec = [%stri let codec = [%e codec_expr]] in
  [ fields_mod; codec ]

(* ---- enums: [type status = Open | In_progress [@@deriving model]] -------------------------------
   A variant of CONSTANT constructors is a closed set of strings on the wire: [Sift.enum] over
   (wire name, constructor). The wire name is the constructor in snake_case ("In_progress" and
   "InProgress" → "in_progress"), or its [@name "…"]. Named [t] (inside a module, like an embedded
   record) it emits [codec] + an empty [Fields] (so an embedding record's path re-export still works);
   any other name [x] emits [x_codec], which a record field typed [x] picks up.

   Beside the codec, the enum's everyday surface — what every app otherwise hand-rolls per enum:
     [xs]         every constructor in declaration order (the English plural of x: stages, statuses,
                  den_types, categories) — [all] when the type is [t]
     [x_slug]     its wire name: the URL word and a <select>'s value, exactly what the codec stores
     [x_of_slug]  back from a wire name ([None] for anything else)
     [x_label]    the human name: its [@label "…"], else the constructor with _ as spaces *)
(** [type status = Open | In_progress [@name "in-progress"] [@@deriving model]] sets an enum
    constructor's wire name (default: the constructor in snake_case). *)
let enum_name_attr =
  Attribute.declare "sift.name" Attribute.Context.constructor_declaration
    Ast_pattern.(single_expr_payload (estring __))
    (fun s -> s)

(** [type status = Draft | Pending [@label "In review"] [@@deriving model]] sets an enum constructor's
    human name, [status_label Pending] = ["In review"] (default: the constructor with _ as spaces). *)
let enum_label_attr =
  Attribute.declare "sift.label" Attribute.Context.constructor_declaration
    Ast_pattern.(single_expr_payload (estring __))
    (fun s -> s)

(* the English plural an enum's case list is named by: stage → stages, status → statuses, category →
   categories, den_type → den_types *)
let plural w =
  let n = String.length w in
  let ends s = n >= String.length s && String.sub w (n - String.length s) (String.length s) = s in
  if ends "s" || ends "x" || ends "z" || ends "ch" || ends "sh" then w ^ "es"
  else if n >= 2 && w.[n - 1] = 'y' && not (String.contains "aeiou" w.[n - 2]) then String.sub w 0 (n - 1) ^ "ies"
  else w ^ "s"

let snake_case c =
  let b = Buffer.create (String.length c + 4) in
  String.iteri
    (fun i ch ->
      match ch with
      | 'A' .. 'Z' ->
          let prev = if i > 0 then c.[i - 1] else '_' in
          if i > 0 && prev <> '_' && not (prev >= 'A' && prev <= 'Z') then Buffer.add_char b '_';
          Buffer.add_char b (Char.lowercase_ascii ch)
      | _ -> Buffer.add_char b ch)
    c;
  Buffer.contents b

let enum_core ~loc (td : type_declaration) (cds : constructor_declaration list) : structure =
  let module B = Ast_builder.Default in
  let name = td.ptype_name.txt in
  let known = Attribute.[ name enum_name_attr; name enum_label_attr ] in
  List.iter (fun cd -> check_attributes td ~of_:"a case of an enum" known cd.pcd_attributes) cds;
  let case cd =
    (match (cd.pcd_args, cd.pcd_res) with
     | Pcstr_tuple [], None -> ()
     | _ ->
         Location.raise_errorf ~loc:cd.pcd_loc
           "fennec.model: %s carries data — an enum is constant constructors only (for a tagged union \
            use Sift.variant)"
           cd.pcd_name.txt);
    let wire = match Attribute.get enum_name_attr cd with Some w -> w | None -> snake_case cd.pcd_name.txt in
    let label =
      match Attribute.get enum_label_attr cd with
      | Some l -> l
      | None -> String.map (fun c -> if c = '_' then ' ' else c) cd.pcd_name.txt
    in
    (cd.pcd_name.txt, wire, label)
  in
  let cases = List.map case cds in
  let ctor c = B.pexp_construct ~loc { txt = Lident c; loc } None in
  let pctor c = B.ppat_construct ~loc { txt = Lident c; loc } None in
  let codec =
    [%expr Sift.enum [%e B.elist ~loc (List.map (fun (c, w, _) -> B.pexp_tuple ~loc [ B.estring ~loc w; ctor c ]) cases)]]
  in
  let str_of pick = B.pexp_function_cases ~loc (List.map (fun ((c, _, _) as x) -> B.case ~lhs:(pctor c) ~guard:None ~rhs:(B.estring ~loc (pick x))) cases) in
  let of_slug =
    B.pexp_function_cases ~loc
      (List.map (fun (c, w, _) -> B.case ~lhs:(B.pstring ~loc w) ~guard:None ~rhs:[%expr Some [%e ctor c]]) cases
      @ [ B.case ~lhs:(B.ppat_any ~loc) ~guard:None ~rhs:[%expr None] ])
  in
  let named n e = B.pstr_value ~loc Nonrecursive [ B.value_binding ~loc ~pat:(B.pvar ~loc n) ~expr:e ] in
  let pre = if name = "t" then "" else name ^ "_" in
  let surface =
    [ named (if name = "t" then "all" else plural name) (B.elist ~loc (List.map (fun (c, _, _) -> ctor c) cases));
      named (pre ^ "slug") (str_of (fun (_, w, _) -> w));
      named (pre ^ "of_slug") of_slug;
      named (pre ^ "label") (str_of (fun (_, _, l) -> l)) ]
  in
  if name = "t" then
    [ [%stri let codec = [%e codec]];
      B.pstr_module ~loc
        (B.module_binding ~loc ~name:{ txt = Some "Fields"; loc } ~expr:(B.pmod_structure ~loc [])) ]
    @ surface
  else named (name ^ "_codec") codec :: surface

(* [@@deriving model]: the DB-agnostic model — just [Fields] + [codec], for forms / JSON APIs / any
   shape that isn't a Mongo collection. The collection deriver below is this plus the Mongo tail. *)
let expand_model ~ctxt (_rec : rec_flag) (tds : type_declaration list) : structure =
  let loc = Expansion_context.Deriver.derived_item_loc ctxt in
  match tds with
  | [ ({ ptype_kind = Ptype_record labels; ptype_name; _ } as td) ] when ptype_name.txt = "t" -> model_core ~loc td labels
  | [ ({ ptype_kind = Ptype_variant cds; _ } as td) ] -> enum_core ~loc td cds
  | _ ->
      Location.raise_errorf ~loc
        "fennec.model: expects a single record type named t, or a variant of constant constructors (an enum)"

(* [@@deriving model] — generates [Fields] + [codec] from a record: the DB-agnostic typed model (forms,
   JSON APIs, method args). Fennec's [collection] deriver ({!Collection_deriver}) reuses {!model_core}
   and adds the Mongo/store tail. Registered globally on module load. *)
(** [type t = { email : string; [@email] message : string } [@@deriving model]] derives a typed model
    with no database: a codec (JSON / BSON) and validation from the field attributes — for a form, a
    JSON API body or a method argument. A field of type [_ option] is optional (absent or null decodes
    to [None]; [None] omits the key) and a [_ list] field defaults to [[]]. On a variant of constant
    constructors it derives an enum. For a stored collection use [@@deriving collection]. *)
let deriver_model =
  Deriving.add "model" ~str_type_decl:(Deriving.Generator.V2.make Deriving.Args.empty (fun ~ctxt (rf, tds) -> expand_model ~ctxt rf tds))

let () = ignore deriver_model
