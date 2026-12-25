module Make (R : Reactive.REACTIVE) = struct
  (* burrow's typed documents, written and read through the reactive collection, which mints the ids and tells whoever listens. Nothing in there asks for array
     filters or a collation. *)
  module Store = struct
    type collection = R.Collection.t

    let insert = R.Collection.insert
    let insert_many = R.Collection.insert_many
    let update c ?multi ?upsert ?filters:_ ?collation:_ selector change = R.Collection.update c ?multi ?upsert selector change
    let remove ?collation:_ c selector = R.Collection.remove c selector

    let cursor c (q : Burrow_core.Backend.query) =
      let limit = if q.limit = 0 then None else Some q.limit in
      R.Collection.find c ~selector:q.selector ~sort:q.sort ~skip:q.skip ?limit ~fields:q.fields ()

    let find c q = R.Collection.fetch (cursor c q)
    let find_one c (q : Burrow_core.Backend.query) = R.Collection.find_one c ~selector:q.selector ~sort:q.sort ~fields:q.fields ()
    let count ?collation:_ c selector = R.Collection.count c ~selector ()
    let distinct ?collation:_ c key selector = R.Collection.distinct c ~key ~selector ()
    let aggregate ?collation:_ c stages = R.Collection.aggregate c stages

    let ensure_index ?partial ?expire_after:_ ?options ?collation:_ ?(name = "") ?(unique = false) ?(sparse = false) c ~keys =
      R.Collection.ensure_index ?partial ?options c ~name ~keys ~unique ~sparse

    let drop_index = R.Collection.drop_index
    let index_names = R.Collection.index_names
    let ensure_validator = R.Collection.ensure_validator
  end

  include Burrow_sift.Typed.Make (Store)

  let failed what refused = Printf.eprintf "fennec: %s could not be made: %s\n%!" what (Printexc.to_string refused)

  let attach def backend =
    let t = over (R.Collection.create ~name:(Def.name def) backend) def in
    prepare ~failed t;
    t

  (* a limit is how many there may be, so with zero there are none, where a database takes it for no limit *)
  let within ?skip ?limit read =
    match limit with Some n when n <= 0 -> [] | _ -> read ?skip:(Option.map (max 0) skip) ?limit ()

  let find t ?where ?sort ?skip ?limit () = within ?skip ?limit (find t ?where ?sort)
  let project t p ?where ?sort ?skip ?limit () = within ?skip ?limit (project t p ?where ?sort)

  let cursor t ?(where = []) ?sort ?skip ?limit ?project () =
    R.Collection.find (collection t) ~selector:(Filter.to_bson (Filter.all where)) ?sort:(Option.map Sort.to_bson sort) ?skip ?limit
      ?fields:(Option.map Projection.to_bson project) ()

  let upsert t ?(multi = false) ~where change =
    let { R.Collection.number_affected; inserted_id } =
      telling_taken t (fun () -> R.Collection.upsert (collection t) ~multi (Filter.to_bson (Filter.all where)) (Update.to_bson change))
    in
    (number_affected, inserted_id)
end

let () = Burrow_sift.Typed.notice := fun line -> prerr_endline ("fennec: " ^ line)
