(* Trails: short links with an API and no pages. Whoever uses it is a program, so all that goes wrong is told in JSON. *)

(* what there is, as the addresses themselves say it *)
let what_there_is routes conn =
  let route (r : Paw.Endpoint.route_info) = Bson.doc [ ("method", Bson.str (Paw.Http.string_of_meth r.meth)); ("path", Bson.str r.path); ("what", Bson.str r.doc) ] in
  Fennec.Fur.Respond.bson conn
    (Bson.doc
       [ ("service", Bson.str "trails"); ("version", Bson.str "v1"); ("auth", Bson.str "/v1/keys takes the root token, all else below /v1 an api key");
         ("routes", Bson.array (List.map route routes)) ])

let api = Fennec.endpoint "api" [ Routes.api ] |> Paw.max_body 65_536 |> Paw.describe "/v1" what_there_is ~doc:"this self-description"
let () = Fennec.serve [ api ]
