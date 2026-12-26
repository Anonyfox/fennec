type ('doc, 'row) shape = Whole : ('doc, 'doc) shape | Part of 'row Projection.t

type ('doc, 'row) t = {
  collection : 'doc Def.t;
  where : Filter.t list;
  sort : Sort.t option;
  limit : int option;
  total : bool;
  shape : ('doc, 'row) shape;
}

let of_ collection ?(where = []) ?sort ?limit ?(total = false) () = { collection; where; sort; limit; total; shape = Whole }
let fields shown { collection; where; sort; limit; total; shape = _ } = { collection; where; sort; limit; total; shape = Part shown }
let fields_of (type doc row) (rows : (doc, row) t) : Bson.t option = match rows.shape with Whole -> None | Part shown -> Some (Projection.with_id shown)

let subscribe publication params =
  Ddp_client.use_subscribe (Ddp_client.default ()) ~name:(Publication.name publication) ~params:(Publication.encode publication params) ()

let live (type doc row) publication params ({ collection; where; sort; limit; shape; _ } : (doc, row) t) : row list Fur.signal =
  ignore (subscribe publication params : bool Fur.signal);
  let page = Ddp_client.default () in
  match shape with
  | Whole -> Ddp_client.find_c page collection ~where ?sort ?limit ()
  | Part shown -> Ddp_client.find_p page collection shown ~where ?sort ?limit ()

let total publication params =
  ignore (subscribe publication params : bool Fur.signal);
  let key = Some (Bson.String (Publication.key (Publication.name publication) (Publication.encode publication params))) in
  let told = Ddp_client.documents (Ddp_client.default ()) Publication.totals in
  Fur.memo (fun () -> Option.fold ~none:0 ~some:Publication.total_of (List.find_opt (fun document -> Bson.get document "_id" = key) (Fur.get told)))
