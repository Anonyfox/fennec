(* The typed collection runtime, server side: a functor over any reactive instance. Every verb
   DELEGATES to the dynamic substrate (one implementation of insert/find/update/remove in the whole
   stack — this layer adds only the boundary translation):

   - writes VALIDATE: [insert] runs the shape's full check battery (encode_checked) and raises
     [Invalid] with the collected, path-tagged errors — an invalid value cannot reach the database
     through the typed layer (a method handler letting it escape yields a 422-style error, not a
     silent bad write);
   - reads DECODE with the skip policy: [find]/[find_one] skip documents that no longer match the
     declared shape (foreign garbage, legacy docs after a tightened rule) and say so once — the UI never
     crashes on them; [find_results] exposes every decode verdict for code that must care;
   - [cursor] yields the substrate's reactive cursor (sorted/windowed/projected) so typed
     collections plug into [publish] unchanged. *)

module Make (R : Reactive.REACTIVE) = struct
  exception Invalid = Sift.Invalid

  type 'a t = { def : 'a Def.t; coll : R.Collection.t }

  (* RECONCILE the declared indexes against what the backend actually has — the lifecycle keystone
     (Meteor never closed this loop): create the missing, DROP the fennec-named orphans (an index we
     created for a since-removed declaration), never touch _id_ or a hand-made index. Idempotent;
     graceful — a failed build (e.g. unique over duplicate data) is logged, not fatal, unless
     [~strict]. Names encode the spec, so a changed declaration auto-migrates (old dropped, new made). *)
  let reconcile_indexes ?(strict = false) (coll : R.Collection.t) (declared : Index.t list) =
    let want = List.map (fun ix -> (Index.name ix, ix)) declared in
    let have = R.Collection.index_names coll in
    (* create the missing *)
    List.iter
      (fun (name, ix) ->
        if not (List.mem name have) then
          try
            R.Collection.ensure_index ?partial:(Index.partial ix) ~options:(Index.options ix) coll ~name ~keys:(Index.keys_bson ix) ~unique:(Index.is_unique ix)
              ~sparse:false
          with e ->
            let msg = Printf.sprintf "fennec/index: could not build %s — %s" name (Printexc.to_string e) in
            if strict then failwith msg else prerr_endline msg)
      want;
    (* drop the fennec-named orphans (declared elsewhere, removed here) *)
    List.iter
      (fun name -> if Index.is_fennec_name name && not (List.mem_assoc name want) then
          try R.Collection.drop_index coll ~name with _ -> ())
      have

  (* wrap an EXISTING reactive collection as a typed handle — cheap, no IO (so the ambient
     server facade can cache one reactive collection and re-wrap per call) *)
  let of_reactive (def : 'a Def.t) (coll : R.Collection.t) : 'a t = { def; coll }

  let reconcile = reconcile_indexes

  (* install the model's structural [{$jsonSchema}] validator on the backend (boot-time, next to the
     index reconcile); graceful — a backend that can't install it (or a transient error) is logged,
     not fatal, so a boot never dies on validator install *)
  let install_validator (coll : R.Collection.t) (v : Bson.t) =
    try R.Collection.ensure_validator coll (Some v)
    with e -> prerr_endline (Printf.sprintf "fennec/validator: could not install — %s" (Printexc.to_string e))

  (* bind the pure declaration to this instance (boot-time, next to publish) + reconcile its indexes *)
  let attach ?strict (def : 'a Def.t) backend : 'a t =
    let coll = R.Collection.create ~name:(Def.name def) backend in
    reconcile_indexes ?strict coll (Def.all_indexes def);
    install_validator coll (Def.validator def);
    { def; coll }

  let collection t = t.coll (* the dynamic escape hatch *)
  let def t = t.def
  let validate t v = Sift.validate (Def.codec t.def) v

  (* the document of a new value. An EMPTY [_id] means "mint one for me" (the [{ id = ""; … }] convention) — it is
     left out so the substrate's id_generation does its job; a non-empty id passes through *)
  let fresh t v =
    match Sift.encode_checked (Def.codec t.def) v with
    | Ok (Bson.Document kvs) -> Bson.Document (List.filter (function "_id", Bson.String "" -> false | _ -> true) kvs)
    | Ok other -> other
    | Error es -> raise (Invalid es)

  (* a value that a unique index has already is a mistake in the input like any other, and said beside its field *)
  let telling_taken t write =
    try write ()
    with Burrow_core.Refused.Refused (code, why) as refused when code = Burrow_core.Refused.duplicate_key -> (
      match Index.taken_in (Def.all_indexes t.def) why with
      | Some field -> raise (Invalid [ Sift.err ~code:"taken" [ field ] "is already taken" ])
      | None -> raise refused)

  let insert t v = let sent = fresh t v in telling_taken t (fun () -> R.Collection.insert t.coll sent)
  let insert_many t vs = let sent = List.map (fresh t) vs in telling_taken t (fun () -> R.Collection.insert_many t.coll sent)

  (* the value as it is stored is the document that was sent, read as any other: nobody has to be asked for it *)
  let create t v =
    let sent = fresh t v in
    let id = telling_taken t (fun () -> R.Collection.insert t.coll sent) in
    let stored = if Bson.get sent "_id" = None then Bson.Document (("_id", Bson.str id) :: Bson.fields sent) else sent in
    Result.value (Sift.decode (Def.codec t.def) stored) ~default:v

  (* [~where] is a LIST of clauses — Filter.[ eq a 1; gt b 2 ] reads as AND (Filter.all) *)
  let sel where = match Filter.all where with [] -> None | q -> Some (Filter.to_bson q)
  let srt = Option.map Sort.to_bson

  let cursor t ?(where = []) ?sort ?skip ?limit ?project () =
    let fields = Option.map Projection.project_doc project in
    R.Collection.find t.coll ?selector:(sel where) ?sort:(srt sort) ?skip ?limit ?fields ()

  (* A document that is skipped looks to everybody as if it were not there. So the log has the first one of each kind: one line,
     and not ten thousand, for a field that is new in the model. *)
  let told = Hashtbl.create 8 and told_lock = Mutex.create ()

  let tell_skipped t document errors =
    let kind = (Def.name t.def, List.map (fun (e : Sift.error) -> (List.nth_opt e.path 0, e.code)) errors) in
    let is_new = Mutex.protect told_lock (fun () -> (not (Hashtbl.mem told kind)) && (Hashtbl.replace told kind (); true)) in
    if is_new then
      Printf.eprintf "fennec: %s %s is skipped wherever it is read, and so is each other one like it: %s%s\n%!" (Def.name t.def)
        (match Bson.get document "_id" with Some id -> Bson.to_string id | None -> "without an _id")
        (Sift.errors_to_string errors)
        (if List.for_all (fun (e : Sift.error) -> e.code = "required") errors then
           ". Give a field that is new in the model a [@default …], or make it an option"
         else "")

  let read t decode document =
    match decode document with
    | Ok v -> Some v
    | Error errors -> tell_skipped t document errors; None

  let read_all t decode cursor = List.filter_map (read t decode) (R.Collection.fetch cursor)

  (* a PROJECTED read: only the projection's fields cross the boundary, decoded into its object type *)
  let find_p t (p : 'o Projection.t) ?(where = []) ?sort ?skip ?limit () : 'o list =
    read_all t (Projection.decode p) (cursor t ~where ?sort ?skip ?limit ~project:p ())

  let find t ?(where = []) ?sort ?skip ?limit () : 'a list =
    read_all t (Sift.decode (Def.codec t.def)) (cursor t ~where ?sort ?skip ?limit ())

  let find_results t ?(where = []) ?sort ?skip ?limit () =
    R.Collection.fetch (cursor t ~where ?sort ?skip ?limit ()) |> List.map (Sift.decode (Def.codec t.def))

  let find_one t ?(where = []) ?sort () : 'a option =
    Option.bind (R.Collection.find_one t.coll ?selector:(sel where) ?sort:(srt sort) ()) (read t (Sift.decode (Def.codec t.def)))

  let count t ?(where = []) () = R.Collection.count t.coll ?selector:(sel where) ()

  let update t ?(multi = true) ~where m =
    telling_taken t (fun () -> R.Collection.update t.coll ~multi (Filter.to_bson (Filter.all where)) (Update.to_bson m))

  let put t id bson =
    let whole = Update.to_bson (Update.whole (Def.codec t.def) bson) in
    ignore (telling_taken t (fun () -> R.Collection.update t.coll ~upsert:true (Bson.doc [ ("_id", id) ]) whole))

  (* typed upsert: the modifier runs whether it matched or inserted ($setOnInsert covers
     insert-only fields). Returns the engine's affected count + any newly-minted id. *)
  let upsert t ?(multi = false) ~where m =
    let r = telling_taken t (fun () -> R.Collection.upsert t.coll ~multi (Filter.to_bson (Filter.all where)) (Update.to_bson m)) in
    (r.R.Collection.number_affected, r.R.Collection.inserted_id)

  let remove t ~where = R.Collection.remove t.coll (Filter.to_bson (Filter.all where))

  (* rows are what the pipeline makes of the documents, so one that its codec does not take is a mistake in one of the
     two, and not a stray document to be skipped *)
  let aggregate t row ?(where = []) stages : 'row list =
    let matching = match sel where with None -> [] | Some selector -> [ Bson.doc [ ("$match", selector) ] ] in
    R.Collection.aggregate t.coll (matching @ stages)
    |> List.map (fun found ->
           match Sift.decode row found with
           | Ok v -> v
           | Error es -> failwith (Printf.sprintf "aggregate %s: a row is not as its codec says — %s" (Def.name t.def) (Sift.errors_to_string es)))

  (* distinct values of one field across the matching docs, decoded to the field's type (values
     that don't decode are skipped — the read policy) *)
  let distinct t (f : 'b Sift.field) ?(where = []) () : 'b list =
    R.Collection.distinct t.coll ~key:(Sift.field_name f) ?selector:(sel where) ()
    |> List.filter_map (fun v -> match Sift.field_get f (Bson.doc [ (Sift.field_name f, v) ]) with Ok x -> Some x | Error _ -> None)
end
