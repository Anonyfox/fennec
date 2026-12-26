open Ppxlib
open Fur_ppx_rules

let by_hand =
  { For_the_server.function_ = "method_"; argument = "server"; instead = "Pulse.method_ \"add_note\" ~args ~result ~server:(fun caller text -> …) ()" }

(* core_type -> the Sift codec for the wire contract. Unlike Sift's [base_codec] (which strips list/option
   for field-key purposes) this PRESERVES them, since here the type IS the wire shape. *)
let rec codec_of_type ~loc (ct : core_type) : expression =
  let open Ast_builder.Default in
  match ct.ptyp_desc with
  | Ptyp_constr ({ txt = Lident "string"; _ }, []) -> [%expr Fennec_pulse_sift.Sift.string]
  | Ptyp_constr ({ txt = Lident "int"; _ }, []) -> [%expr Fennec_pulse_sift.Sift.int]
  | Ptyp_constr ({ txt = Lident "float"; _ }, []) -> [%expr Fennec_pulse_sift.Sift.float]
  | Ptyp_constr ({ txt = Lident "bool"; _ }, []) -> [%expr Fennec_pulse_sift.Sift.bool]
  | Ptyp_constr ({ txt = Lident "unit"; _ }, []) -> [%expr Fennec_pulse_sift.Sift.unit]
  | Ptyp_constr ({ txt = Lident "list"; _ }, [ el ]) -> [%expr Fennec_pulse_sift.Sift.list [%e codec_of_type ~loc el]]
  | Ptyp_constr ({ txt = Lident "option"; _ }, [ el ]) -> [%expr Fennec_pulse_sift.Sift.option [%e codec_of_type ~loc el]]
  | Ptyp_constr ({ txt = Lident "t"; _ }, []) -> [%expr codec]
  | Ptyp_constr ({ txt = Ldot (m, "t"); _ }, []) -> pexp_ident ~loc { txt = Ldot (m, "codec"); loc }
  | _ ->
      Location.raise_errorf ~loc
        "fennec: a method argument/result must be serializable — a primitive (string/int/float/bool/unit), \
         a list/option of one, or a [@@deriving model] type written M.t; this type isn't"

let args_codec ~loc (codecs : expression list) : expression =
  match codecs with
  | [] -> [%expr Fennec_pulse_sift.Sift.a0]
  | [ c ] -> [%expr Fennec_pulse_sift.Sift.a1 [%e c]]
  | [ c1; c2 ] -> [%expr Fennec_pulse_sift.Sift.a2 [%e c1] [%e c2]]
  | [ c1; c2; c3 ] -> [%expr Fennec_pulse_sift.Sift.a3 [%e c1] [%e c2] [%e c3]]
  | _ ->
      Location.raise_errorf ~loc
        "fennec: a method takes at most 3 arguments; group extra ones into a [@@deriving model] record"

(** [let%optimistic add_task title = Task.create { Task.id = ""; title; body = "" }] is a method's
    optimistic update (latency compensation, Meteor's client stub / method
    simulation): the browser applies this guess to its reactive store instantly, before the server
    answers — the UI updates without waiting, and rolls back if the server rejects the call. Written next
    to the method in web/methods/<name>.mlx; never runs on the server. It only predicts a call's effect: to
    call a method from the client, use {!Pulse.call} instead. *)

(** [let%authorize echo message = if Pulse.user_id () = None then Pulse.forbidden ()] is a method's
    authorization guard: restrict who may call a method — only signed-in users, admins, the owner. It
    runs on the server before the handler, with the method's own arguments, and denies the call by
    raising [Pulse.forbidden]; the caller is ambient: [Pulse.user_id ()]. *)

(** [let[@limit 10, 1.] send_message … = …] rate-limits a method per caller: a burst of 10, then one a
    second (Meteor's DDPRateLimiter rule, in one attribute). Server-side, charged before the
    [let%authorize] guard and the body; an empty bucket denies the call ([Pulse.limit]). *)
let limit ~name (vb : value_binding) : expression option =
  List.find_map
    (fun a ->
      if a.attr_name.txt <> "limit" then None
      else
        let loc = a.attr_loc in
        match a.attr_payload with
        | PStr [ { pstr_desc = Pstr_eval ([%expr 0, [%e? _]], _); _ } ] ->
            Location.raise_errorf ~loc "fennec: a limit of 0 at once would let nobody call this method. Without [@limit] everybody may, as often as they like"
        | PStr [ { pstr_desc = Pstr_eval ([%expr [%e? burst], [%e? per_second]], _); _ } ] ->
            Some
              [%expr
                Fennec_pulse_live_client.Pulse.limit ~name:[%e Ast_builder.Default.estring ~loc name] ~burst:[%e burst]
                  ~per_second:[%e per_second] ()]
        | _ ->
            Location.raise_errorf ~loc
              "fennec: write a method's rate limit as [@limit burst, per_second] — e.g. [@limit 10, 1.] (10 at once, then one a second, per caller)")
    vb.pvb_attributes

let lower str =
  let open Ast_builder.Default in
  let name = Tree.name_of_file str in
  let refuse loc format = Location.raise_errorf ~loc ("fennec: " ^^ format) in
  (* pass 1: pull out the optional slots, dropping their items.
     - [let%optimistic … = …] — the client's latency-compensation guess. A SEPARATE function from the
       (server-only, stripped) handler, so it can differ intelligently AND no server code can leak into
       it (the handler is removed from the client build wholesale; the slot is the only thing that runs
       there). Spliced into ?stub below.
     - [let%authorize f args… = …] — a guard run before the handler, SERVER-SIDE (authoritative; auth is
       never the client's call). It takes the SAME params as the method and gates on the AMBIENT caller
       ([Pulse.user_id ()], Meteor's [this.userId] — no [inv] parameter); it raises to deny ([Pulse.forbidden]).
       The optimistic guess stays ungated and simply rolls back if the server denies — so an unauthorized
       action's optimistic row reverts, like any rejected method. *)
  let slot_of item =
    match item.pstr_desc with
    | Pstr_extension (({ txt = ("optimistic" | "authorize") as slot; loc }, payload), _) -> (
        match payload with
        | PStr [ { pstr_desc = Pstr_value (_, [ vb ]); _ } ] when Tree.binds name vb -> Some (slot, vb)
        | _ -> refuse loc "a let%%%s goes with the method of its file, under the same name: `let%%%s %s … = …`" slot slot name)
    | _ -> None
  in
  let slots = List.filter_map slot_of str in
  (* A slot may use what stands above it, also below the method. So the method takes the place of the last slot. *)
  let str =
    let before, own, after =
      List.fold_left
        (fun (before, own, after) item ->
          if Option.is_some (slot_of item) then (after @ before, own, [])
          else if own <> [] then (before, own, item :: after)
          else if Tree.defines name item then (before, [ item ], after)
          else (item :: before, own, after))
        ([], [], []) str
    in
    List.rev before @ own @ List.rev after
  in
  let slot wanted =
    match List.filter (fun (slot, _) -> slot = wanted) slots with
    | [] -> None
    | [ (_, vb) ] -> Some vb.pvb_expr
    | _ :: (_, again) :: _ -> refuse again.pvb_pat.ppat_loc "a method has one let%%%s, and this is another" wanted
  in
  let optimistic = slot "optimistic" and authorize = slot "authorize" in
  let as_in = Printf.sprintf "as in `let %s (text : string) : unit = …`" name in
  (match (List.filter (Tree.defines name) str, str) with
  | [ { pstr_desc = Pstr_value (Nonrecursive, [ _ ]); _ } ], _ | [], [] -> ()
  | [ { pstr_loc; _ } ], _ ->
      refuse pstr_loc "a method stands by itself, without `rec` and `and`, %s. What it needs beside it is a helper of its own" as_in
  | _ :: { pstr_loc; _ } :: _, _ -> refuse pstr_loc "a file has one method, and this is a second `%s`" name
  | [], first :: _ ->
      refuse first.pstr_loc
        "a file of web/methods/ has the method of its name, %s. A helper that only the server uses can stand beside it, or in a \
         plain .ml of this folder"
        as_in);
  (* pass 2: lower the filename-named function (the server handler) into the Pulse.method_ seam, deriving
     the contract from its signature. *)
  List.map
    (fun item ->
      match item.pstr_desc with
      | Pstr_value (rf, [ vb ]) when Tree.binds name vb -> (
        match vb.pvb_expr.pexp_desc with
        | Pexp_function (params, Some (Pconstraint ret_ty), Pfunction_body body) ->
            let loc = vb.pvb_loc in
            (* each parameter must be type-annotated — the wire contract is read off the signature *)
            let parts =
              List.map
                (fun p ->
                  match p.pparam_desc with
                  | Pparam_val (_lbl, _def, pat) -> (
                    match pat.ppat_desc with
                    | Ppat_constraint (inner, ty) -> (ty, inner)
                    | _ ->
                        Location.raise_errorf ~loc:pat.ppat_loc
                          "fennec: annotate this method parameter's type — the wire contract is derived \
                           from the signature")
                  | Pparam_newtype _ ->
                      Location.raise_errorf ~loc:p.pparam_loc "fennec: a method parameter must be a value")
                params
            in
            let args_e = args_codec ~loc (List.map (fun (ty, _) -> codec_of_type ~loc ty) parts) in
            let result_e = codec_of_type ~loc ret_ty in
            (* the handler receives the args by the SAME patterns the author wrote (a tuple if >1) *)
            let argpat = match List.map snd parts with [ p ] -> p | ps -> ppat_tuple ~loc ps in
            (* a [let%authorize] guard runs first, server-side, applied to the same args (deny = raise) *)
            let server_body =
              match authorize with
              | None -> body
              | Some guard ->
                  let arg_vars =
                    List.map
                      (fun (_ty, pat) ->
                        match pat.ppat_desc with
                        | Ppat_var { txt; loc } -> evar ~loc txt
                        | _ ->
                            Location.raise_errorf ~loc:pat.ppat_loc
                              "fennec: a method using let%%authorize needs plain-name parameters (the guard \
                               is applied to them)")
                      parts
                  in
                  let guard_app = pexp_apply ~loc guard (List.map (fun e -> (Nolabel, e)) arg_vars) in
                  [%expr
                    [%e guard_app];
                    [%e body]]
            in
            let server_body =
              match limit ~name vb with
              | None -> server_body
              | Some charge ->
                  [%expr
                    [%e charge];
                    [%e server_body]]
            in
            (* the handler + its [let%authorize] guard take ONLY the method's params — the caller is ambient
               (Pulse.user_id (), Meteor's [this.userId]), bound around the handler by the server facade. *)
            let server_fn = [%expr fun _inv [%p argpat] -> [%e server_body]] in
            (* the optimistic stub: run the slot's body under [Coll_writer.with_sim] so its model verbs
               predict the local cache. The slot fn is applied to fresh arg vars matching the contract's
               arity, and its result is [ignore]d HERE — so the slot body stays a straight expression,
               no [ignore] in userland. *)
            let stub_opt =
              Option.map
                (fun slot_fn ->
                  let argvars = List.mapi (fun i _ -> Printf.sprintf "__a%d" i) parts in
                  let stub_argpat =
                    match argvars with [ v ] -> pvar ~loc v | vs -> ppat_tuple ~loc (List.map (pvar ~loc) vs)
                  in
                  let applied = pexp_apply ~loc slot_fn (List.map (fun v -> (Nolabel, evar ~loc v)) argvars) in
                  [%expr fun __w [%p stub_argpat] -> Fennec_pulse_live_client.Coll_writer.with_sim __w (fun () -> ignore [%e applied])])
                optimistic
            in
            let call =
              match stub_opt with
              | None ->
                  [%expr
                    Fennec_pulse_live_client.Pulse.method_ [%e estring ~loc name] ~args:[%e args_e] ~result:[%e result_e]
                      ~server:[%e server_fn] ()]
              | Some stub ->
                  [%expr
                    Fennec_pulse_live_client.Pulse.method_ [%e estring ~loc name] ~args:[%e args_e] ~result:[%e result_e]
                      ~stub:[%e stub] ~server:[%e server_fn] ()]
            in
            let pvb_attributes = List.filter (fun a -> a.attr_name.txt <> "limit") vb.pvb_attributes in
            { item with pstr_desc = Pstr_value (rf, [ { vb with pvb_expr = call; pvb_attributes } ]) }
        | Pexp_function _ ->
            refuse vb.pvb_pat.ppat_loc "annotate what this method returns — the wire contract is derived from the signature, %s" as_in
        | _ when not (For_the_server.calls by_hand vb.pvb_expr) ->
            (* whatever it is, nobody could say which part of it is the server's *)
            refuse vb.pvb_expr.pexp_loc "a method is written as a function, %s, or as a call of `Pulse.method_`" as_in
        | _ -> (
            match (slots, List.find_opt (fun a -> a.attr_name.txt = "limit") vb.pvb_attributes) with
            | (slot, _) :: _, _ ->
                refuse vb.pvb_expr.pexp_loc
                  "a let%%%s goes with a method that is written as a function. Beside `Pulse.method_` nothing would run it: put it \
                   into ~%s"
                  slot
                  (if slot = "optimistic" then "stub" else "server")
            | [], Some { attr_loc; _ } ->
                refuse attr_loc
                  "[@limit] goes with a method that is written as a function. Beside `Pulse.method_` nothing would charge it: call \
                   `Pulse.limit` in its ~server"
            | [], None -> item))
      | _ -> item)
    str
