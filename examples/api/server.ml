(* Trails: short links with an API and no pages. Whoever uses it is a program. *)

module Respond = Fennec.Fur.Respond

let too_many wait conn = Respond.error ~status:429 ~headers:[ ("retry-after", string_of_int wait) ] conn "rate limit exceeded"

(* a key may write so often, and an address follow trails so often *)
let writes =
  Paw.Rate_limit.make ~capacity:20 ~per_second:10.0 ~deny:too_many
    ~key:(fun conn -> match Paw.Conn.get conn Caller.key with Some key -> "key:" ^ key.id | None -> "anon")
    ()

let hops = Paw.Rate_limit.make ~capacity:100 ~per_second:50.0 ~deny:too_many ()

let limits conn =
  let below prefix = String.starts_with ~prefix (Paw.Conn.path conn) in
  match Paw.Conn.meth conn with
  | POST | PUT | PATCH | DELETE when below "/v1/" -> writes conn
  | _ -> if below "/t/" then hops conn else conn

(* what there is, as the addresses themselves say it *)
let what_there_is routes conn =
  let route (r : Paw.Endpoint.route_info) =
    let auth = match Caller.needed r.path with Root_token -> "root token" | Key -> "api key" | Nothing -> "none" in
    Bson.doc [ ("method", Bson.str (Paw.Http.string_of_meth r.meth)); ("path", Bson.str r.path); ("auth", Bson.str auth); ("what", Bson.str r.doc) ]
  in
  Respond.bson conn (Bson.doc [ ("service", Bson.str "trails"); ("version", Bson.str "v1"); ("routes", Bson.array (List.map route routes)) ])

let api =
  Paw.endpoint ~name:"api" ~hosts:[ "*" ] ()
  |> Paw.prepend (Paw.Health.make ())
  |> Paw.pipe [ Paw.Logger.make (); Paw.Body_limit.make ~max_bytes:65_536 (); Caller.known; limits ]
  |> Paw.describe "/v1" what_there_is ~doc:"this self-description"
  |> Fennec.apps [ Pages.Routes.api ]

(* an unknown address, a wrong method, a crash: all of it is told in JSON *)
let () = Fennec.serve ~on_error:Paw.json_errors [ api ]
