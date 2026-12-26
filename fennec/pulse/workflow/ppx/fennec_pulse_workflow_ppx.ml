(* The reactions ppx — makes a [@workflow] function read like an ordinary function while the
   transaction + reactions stay transparent. It is pure sugar over {!Fennec_pulse_workflow}.

     let[@workflow] f arg = body          ⇒   f runs in one transaction, with its before/after hooks
     let[@after  f] hook x   = …          ⇒   let () = __after__f  hook   (hook fires post-commit)
     let[@before f] guard x  = …          ⇒   let () = __before__f guard  (guard runs in the tx; raise = veto)
     let[@cron "expr"] job () = …         ⇒   let () = Schedule.cron  "expr" ~name:"file.job" job
     let[@every secs]  job () = …         ⇒   let () = Schedule.every  secs   ~name:"file.job" job
     let[@always]      work () = …        ⇒   let () = Always.register ~name:"file.work" work

   THE TYPED COMPANION TRICK. For each [@workflow] f, the ppx emits two hook lists and a wrapped
   function that USES them — so OCaml *infers* the lists' element types from f's argument and result.
   It also emits typed registrars [__after__f] / [__before__f]. So [@after f] hook becomes a normal,
   type-checked call [__after__f hook] (hook must match f's result type) — no Obj, no stringly registry.
   And because that call references f's companion, a hook's module DEPENDS ON its target's module, so a
   cross-module reaction cycle is a module dependency cycle dune rejects; an intra-module cycle is caught
   here. [@cron]/[@every] type-force a [unit -> unit] job. *)

open Ppxlib

(** [let[@workflow] place_order email slug = …] makes a function one atomic transaction: every write
    in it commits together when it returns, or none does when it raises (a rollback). Business logic
    lives in workflows/; call it like any function, from a handler, a method or another workflow (a
    nested one joins the outer transaction). Concurrent callers are serialized, so two buyers racing
    for the last item get one order and one exception, never an oversell. Parameters are a plain
    function's — several curried ([let[@workflow] add_deal uid den title value]), ~labelled, or one
    tuple. *)
let workflow_attr = Attribute.declare "workflow" Attribute.Context.value_binding Ast_pattern.(pstr nil) ()

(** [let[@after place_order] confirm (o : Order.t) = …] is a reaction: it runs after the workflow
    COMMITS, with its result — the place for what follows from it outside of the database, such as a call to another
    service. A mail that is sent here is delivered exactly once from the outbox; a rolled-back workflow fires nothing. Type
    checked: the reaction must take the workflow's result type. *)
let after_attr = Attribute.declare "after" Attribute.Context.value_binding Ast_pattern.(single_expr_payload __) (fun e -> e)

(** [let[@before place_order] guard email slug = …] runs inside the workflow's transaction before
    its body, with the workflow's own parameters in the same shape — a guard that validates or enforces
    a rule, and vetoes the whole workflow by raising. *)
let before_attr = Attribute.declare "before" Attribute.Context.value_binding Ast_pattern.(single_expr_payload __) (fun e -> e)

(** [let[@cron "0 3 * * *"] nightly_cleanup () = …] schedules a background job: run it on a cron expression
    (minute hour day month weekday — "0 3 * * *" is nightly at 03:00, "0 7 * * 1" Mondays at 07:00).
    Registered at boot because the workflows library links whole ([library_flags -linkall]), even when nothing else calls it. A
    failing job (one that raises) is logged and runs again at its next slot; to retry an effect that
    must not be lost, send it from a workflow or a [let[@after]] reaction, where the outbox retries it. *)
let cron_attr = Attribute.declare "cron" Attribute.Context.value_binding Ast_pattern.(single_expr_payload (estring __)) (fun s -> s)

(** [let[@every 60.] sweep () = …] runs a background job periodically, every N seconds — every minute, every hour
    (60 or 3600 seconds) — an interval, for polling or recurring maintenance. Registered at boot like a [@cron] job. *)
let every_attr = Attribute.declare "every" Attribute.Context.value_binding Ast_pattern.(single_expr_payload __) (fun e -> e)

(** [let[@always] follow_the_mailbox () = …] keeps a worker running forever, on one server: a queue that is worked off, a connection that
    is kept open, changes elsewhere that are followed. It is a loop of its own, and it is no transaction. When it falls or returns it begins again, and when its server
    goes, another one takes it over. *)
let always_attr = Attribute.declare "always" Attribute.Context.value_binding Ast_pattern.(pstr nil) ()

let consumed = [ "workflow"; "after"; "before"; "cron"; "every"; "always" ]

module B = Ast_builder.Default

(* the bound name of a binding ([let foo …] / [let (foo : t) …]), if it is a simple variable *)
let rec binding_name vb =
  match vb.pvb_pat.ppat_desc with
  | Ppat_var { txt; _ } -> Some txt
  | Ppat_constraint (p, _) -> binding_name { vb with pvb_pat = p }
  | _ -> None

(* the before-guards take EXACTLY the workflow's parameters, in its own shape — curried, labelled or a
   tuple — so a guard reads like the workflow it guards. Each value parameter is aliased to a fresh
   name ([(pat as __wf_arg0)] — whatever the pattern: a name, a tuple, a constraint), and every guard
   is applied to all of them, labels kept. *)
let alias_params loc params =
  List.mapi
    (fun i p ->
      match p.pparam_desc with
      | Pparam_val (Optional _, _, _) ->
        Location.raise_errorf ~loc:p.pparam_loc
          "fennec reactions: a [@workflow] takes plain or ~labelled parameters, not ?optional ones"
      | Pparam_val (lbl, def, pat) ->
        let name = Printf.sprintf "__wf_arg%d" i in
        ({ p with pparam_desc = Pparam_val (lbl, def, B.ppat_alias ~loc pat { txt = name; loc }) }, Some (lbl, B.evar ~loc name))
      | Pparam_newtype _ -> (p, None))
    params
  |> List.split
  |> fun (ps, args) -> (ps, List.filter_map Fun.id args)

(* a target written as a bare name ([@after f]) is local; [@after M.f] is external (its cycle, if any,
   is caught by the module-dependency-cycle rule, not here) *)
let local_target (e : expression) = match e.pexp_desc with Pexp_ident { txt = Lident n; _ } -> Some n | _ -> None

(* turn the target reference in [@after f] / [@after M.f] into its registrar [__after__f] / [M.__after__f] *)
let registrar_ident ~prefix loc (e : expression) : expression =
  let rename = function Lident n -> Lident (prefix ^ n) | Ldot (p, n) -> Ldot (p, prefix ^ n) | l -> l in
  match e.pexp_desc with
  | Pexp_ident { txt; _ } -> B.pexp_ident ~loc { txt = rename txt; loc }
  | _ -> Location.raise_errorf ~loc "fennec reactions: @after/@before expects a workflow name (e.g. @after place)"

let warn_off_32 ~loc =
  { attr_name = { txt = "warning"; loc }; attr_payload = PStr [ B.pstr_eval ~loc (B.estring ~loc "-32") [] ]; attr_loc = loc }

let strip_vb vb =
  { vb with pvb_attributes = List.filter (fun a -> not (List.mem a.attr_name.txt consumed)) vb.pvb_attributes }

(* lower a [@workflow] binding: returns the wrapped binding + the companion items (the two hook-list
   refs to emit BEFORE it, and the two registrars to emit AFTER it) *)
let make_workflow vb : value_binding * structure * structure =
  let loc = vb.pvb_loc in
  let name =
    match binding_name vb with
    | Some n -> n
    | None -> Location.raise_errorf ~loc "fennec reactions: [@workflow] must be on a named function"
  in
  let befores_ref = "__" ^ name ^ "_befores" and afters_ref = "__" ^ name ^ "_afters" in
  match vb.pvb_expr.pexp_desc with
  | Pexp_function (params, constr, Pfunction_body body) ->
      let params, args = alias_params loc params in
      let guard_call = B.pexp_apply ~loc [%expr __g] args in
      let new_body =
        [%expr
          Fennec_pulse_workflow.Workflow.exec ~name:[%e B.estring ~loc name]
            ~befores:(List.map (fun __g () -> [%e guard_call]) ![%e B.evar ~loc befores_ref])
            ~afters:![%e B.evar ~loc afters_ref] ()
            (fun () -> [%e body])]
      in
      let wrapped = { vb with pvb_expr = { vb.pvb_expr with pexp_desc = Pexp_function (params, constr, Pfunction_body new_body) } } in
      let mk_ref n = B.pstr_value ~loc Nonrecursive [ B.value_binding ~loc ~pat:(B.pvar ~loc n) ~expr:[%expr ref []] ] in
      let mk_registrar fn list_ref =
        let expr = [%expr fun h -> [%e B.evar ~loc list_ref] := ![%e B.evar ~loc list_ref] @ [ h ]] in
        B.pstr_value ~loc Nonrecursive
          [ { (B.value_binding ~loc ~pat:(B.pvar ~loc fn) ~expr) with pvb_attributes = [ warn_off_32 ~loc ] } ]
      in
      ( wrapped,
        [ mk_ref befores_ref; mk_ref afters_ref ],
        [ mk_registrar ("__after__" ^ name) afters_ref; mk_registrar ("__before__" ^ name) befores_ref ] )
  | _ -> Location.raise_errorf ~loc:vb.pvb_expr.pexp_loc "fennec reactions: [@workflow] must be on a function (fun arg -> …)"

(* the registration emitted for a reaction / schedule binding (the binding itself is kept as-is) *)
let registration_for vb : structure_item option =
  let loc = vb.pvb_loc in
  let hook () =
    match binding_name vb with
    | Some n -> B.evar ~loc n
    | None -> Location.raise_errorf ~loc "fennec reactions: this annotation must be on a named binding"
  in
  let job_name () =
    match binding_name vb with
    (* servers share out the work by this name, and two files may each have a [sweep] *)
    | Some n -> B.estring ~loc (Filename.remove_extension (Filename.basename loc.loc_start.pos_fname) ^ "." ^ n)
    | None -> Location.raise_errorf ~loc "fennec reactions: @cron/@every/@always must be on a named function"
  in
  match Attribute.get after_attr vb with
  | Some target -> Some [%stri let () = [%e registrar_ident ~prefix:"__after__" loc target] [%e hook ()]]
  | None -> (
      match Attribute.get before_attr vb with
      | Some target -> Some [%stri let () = [%e registrar_ident ~prefix:"__before__" loc target] [%e hook ()]]
      | None -> (
          match Attribute.get cron_attr vb with
          | Some expr -> Some [%stri let () = Fennec_pulse_workflow.Schedule.cron [%e B.estring ~loc expr] ~name:[%e job_name ()] [%e hook ()]]
          | None -> (
              match Attribute.get every_attr vb with
              | Some dur -> Some [%stri let () = Fennec_pulse_workflow.Schedule.every [%e dur] ~name:[%e job_name ()] [%e hook ()]]
              | None ->
                Option.map (fun () -> [%stri let () = Fennec_pulse_workflow.Always.register ~name:[%e job_name ()] [%e hook ()]]) (Attribute.get always_attr vb))))

(* compile-time intra-module circuit-breaker: reject a cycle in the local @after/@before edge graph *)
let check_acyclic edges =
  let succ n = List.filter_map (fun (a, h, _) -> if String.equal a n then Some h else None) edges in
  let loc_of n = match List.find_opt (fun (_, h, _) -> String.equal h n) edges with Some (_, _, l) -> l | None -> Location.none in
  let nodes = List.sort_uniq String.compare (List.concat_map (fun (a, h, _) -> [ a; h ]) edges) in
  let rec dfs path n =
    if List.mem n path then
      Location.raise_errorf ~loc:(loc_of n)
        "fennec reactions: cyclic reaction chain %s — @after/@before edges must be acyclic"
        (String.concat " -> " (List.rev (n :: path)))
    else List.iter (dfs (n :: path)) (succ n)
  in
  List.iter (dfs []) nodes

let impl (str : structure) : structure =
  let edges = ref [] in
  let note vb target =
    match (local_target target, binding_name vb) with Some t, Some h -> edges := (t, h, vb.pvb_loc) :: !edges | _ -> ()
  in
  let result =
    List.concat_map
      (fun item ->
        match item.pstr_desc with
        | Pstr_value (rf, vbs) ->
            let pre = ref [] and post = ref [] in
            let vbs' =
              List.map
                (fun vb ->
                  (match Attribute.get ~mark_as_seen:false after_attr vb with Some t -> note vb t | None -> ());
                  (match Attribute.get ~mark_as_seen:false before_attr vb with Some t -> note vb t | None -> ());
                  let vb =
                    match Attribute.get workflow_attr vb with
                    | Some () ->
                        let wrapped, refs, registrars = make_workflow vb in
                        pre := !pre @ refs;
                        post := !post @ registrars;
                        wrapped
                    | None -> vb
                  in
                  (match registration_for vb with Some it -> post := !post @ [ it ] | None -> ());
                  strip_vb vb)
                vbs
            in
            !pre @ [ { item with pstr_desc = Pstr_value (rf, vbs') } ] @ !post
        | _ -> [ item ])
      str
  in
  check_acyclic !edges;
  result

let () = Driver.register_transformation "fennec_reactions" ~impl
