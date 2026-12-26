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

(* ── typed documents over the reactive engine. What a type says of a document is tested in burrow; here is what stands between ── *)
module%fixture T = Make (Reactive.Mini)

type%fixture task = { id : string; title : string; done_ : bool; tags : string list }
let%fixture f_title () = Sift.(req "title" (min_len 3 (trim string)))
let%fixture f_done () = Sift.(req "done" bool)
let%fixture f_tags () = Sift.(opt_list "tags" (slug string))

let%fixture task_codec () =
  Sift.(
    seal
      (record (fun id title done_ tags -> { id; title; done_; tags })
      |> field doc_id (fun t -> t.id)
      |> field (f_title ()) (fun t -> t.title)
      |> field (f_done ()) (fun t -> t.done_)
      |> field (f_tags ()) (fun t -> t.tags)))

let%fixture task_def () = Def.v "ttasks" (task_codec ()) ~indexes:Index.[ asc (f_done ()); unique (asc (f_title ())) ]
let%fixture task ?(done_ = false) ?(tags = []) title = { id = ""; title; done_; tags }

let%fixture with_tasks titles =
  let h = T.attach (task_def ()) (Minimongo.create ()) in
  ignore (T.insert_many h (List.map task titles)); h

let%test "typed: what is written is checked, and read as it was written" =
  let h = with_tasks [ "  Buy milk " ] in
  let wrong = match T.insert h (task "x" ~tags:[ "Bad Tag" ]) with exception Sift.Invalid es -> List.length es | _ -> 0 in
  let milk = Option.get (T.find_one h ~where:[ Filter.eq (f_title ()) "Buy milk" ] ()) in
  wrong = 2 && T.save h { milk with done_ = true } = { milk with done_ = true }
  && T.find h ~where:[ Filter.eq (f_done ()) true ] () = [ { milk with done_ = true } ]
  && T.count h () = 1 && T.distinct h (f_title ()) () = [ "Buy milk" ]
  && T.remove h ~where:[ Filter.eq Sift.doc_id milk.id ] = 1

let%test "typed: the indexes and the validator are there, also for what is written beside" =
  let h = with_tasks [ "Buy milk" ] in
  List.sort compare (Reactive.Mini.Collection.index_names (T.collection h)) = [ "fx_m_done_1"; "fx_u_title_1" ]
  && (match Reactive.Mini.Collection.insert (T.collection h) (Bson.doc [ ("title", Bson.int 7); ("done", Bson.bool false) ]) with
      | exception Burrow_core.Refused.Refused (121, _) -> true
      | _ -> false)

let%fixture titles () = List.map (fun t -> t.title)

let%test "typed: of a limit of zero there are no documents, and less than none are not skipped" =
  let h = with_tasks [ "Apple"; "Banana"; "Cherry" ] in
  let sort = Sort.(by [ asc (f_title ()) ]) and names = Projection.v ~fields:[ ("title", Bson.int 1); ("_id", Bson.int 0) ] ~decode:(Sift.field_get (f_title ())) in
  let seen ?skip ?limit () = (titles ()) (T.find h ~sort ?skip ?limit ()) in
  let agree ?skip ?limit () =
    seen ?skip ?limit () = T.project h names ~sort ?skip ?limit ()
    && List.length (seen ?skip ?limit ()) = List.length (Reactive.Mini.Collection.fetch (T.cursor h ~sort ?skip ?limit ()))
  in
  seen ~limit:0 () = [] && seen ~limit:(-1) () = [] && seen ~skip:(-1) ~limit:2 () = [ "Apple"; "Banana" ] && seen ~skip:2 () = [ "Cherry" ]
  && agree () && agree ~limit:0 () && agree ~limit:(-1) () && agree ~skip:(-1) () && agree ~skip:1 ~limit:1 ()

let%test "typed: an upsert says how many it changed or which one it made, and what is taken is said at its field" =
  let h = with_tasks [ "Apple"; "Banana" ] in
  let upsert title change = T.upsert h ~where:[ Filter.eq (f_title ()) title ] change in
  upsert "Apple" (Update.set (f_done ()) true) = (1, None)
  && upsert "Apple" (Update.all []) = (1, None)
  && (match upsert "Cherry" (Update.set (f_done ()) false) with 1, Some id -> T.count h ~where:[ Filter.eq Sift.doc_id id ] () = 1 | _ -> false)
  && (match upsert "Apple" (Update.set (f_title ()) "Banana") with
      | exception Sift.Invalid [ { path = [ "title" ]; code = "taken"; _ } ] -> true
      | _ -> false)

let%test "typed: a cursor is what a publication sends, and of a projection only its fields" =
  let h = with_tasks [ "Open A"; "Done B" ] in
  ignore (T.update h ~where:[ Filter.eq (f_title ()) "Done B" ] (Update.set (f_done ()) true));
  let names = Projection.v ~fields:[ ("title", Bson.int 1) ] ~decode:(Sift.field_get (f_title ())) in
  Reactive.Mini.publish "typed_open" (fun _ -> Reactive.Mini.Cursor (T.cursor h ~where:[ Filter.eq (f_done ()) false ] ~project:names ()));
  let seen = ref [] in
  let sub = Reactive.Mini.run_publication "typed_open" ~user_id:None ~params:[] ~on:(function Reactive.Added { fields; _ } -> seen := fields :: !seen | _ -> ()) in
  sub.Reactive.stop ();
  !seen = [ [ ("title", Bson.str "Open A") ] ]
