module Url = Burrow_core.Url

type database = Open of Burrow_db.t | Missing of string
type collection = Of of Burrow_db.collection | Nowhere of string

let database = ref (Missing "the data layer is not booted; Fennec.serve does that when the server starts")

(* in memory it is the same one however often it is opened, as on a disk *)
let memory = lazy (Burrow_db.in_memory ())

let connect ~sw ?net (url : Url.t) =
  match (url, net) with
  | Memory, _ -> Lazy.force memory
  | Burrow ({ endpoint = Some e; _ } as b), Some net -> (
    try Burrow_db.connect_to ~sw ~net url
    with (Unix.Unix_error _ | Eio.Io _) as why ->
      let why =
        match why with
        | Unix.Unix_error (EADDRINUSE, _, _) -> "another program has it"
        | Unix.Unix_error (code, _, _) -> Unix.error_message code
        | why -> Printexc.to_string why
      in
      Printf.eprintf "[fennec] no port for mongosh at %s:%d: %s\n%!" e.host e.port why;
      Burrow_db.connect_to ~sw (Burrow { b with endpoint = None }))
  | Burrow b, None -> Burrow_db.connect_to ~sw (Burrow { b with endpoint = None })
  | (Burrow _ | Mongo _), _ -> Burrow_db.connect_to ~sw url

exception Unusable of { why : string; files : string option }

let () = Printexc.register_printer (function Unusable { why; _ } -> Some ("Fennec: " ^ why) | _ -> None)

let try_connect ~sw ?net url =
  let files = match (url : Url.t) with Burrow { dir; db; _ } -> Some (Filename.concat dir db) | Memory | Mongo _ -> None in
  try connect ~sw ?net url
  with Burrow_core.Query.Refused.Refused (_, why) | Invalid_argument why | Failure why -> raise (Unusable { why; files })

(* without an address an app may well run, and only what asks for data says that there is none *)
let open_ ~sw ?net () =
  Server.install ();
  Option.iter (fun why -> raise (Unusable { why; files = None })) (Fennec_address.mistake ());
  database := match Fennec_address.current () with Missing why -> Missing why | At url -> Open (try_connect ~sw ?net url)

let open_on sw = open_ ~sw ()
let steps = ref []
let on_boot f = steps := f :: !steps

let boot ~sw ~net () =
  open_ ~sw ~net ();
  List.iter (fun f -> f ()) (List.rev !steps)

let collection ~name () = match !database with Open db -> Of (Burrow_db.collection db name) | Missing why -> Nowhere why
let in_memory () = Of (Burrow_db.collection (Burrow_db.in_memory ()) "c")
let it = function Of c -> c | Nowhere why -> failwith ("Fennec: " ^ why)

(* ── each operation there ── *)

let insert c = Burrow_db.insert (it c)
let insert_many c = Burrow_db.insert_many (it c)
let update c = Burrow_db.update (it c)
let remove ?collation c = Burrow_db.remove ?collation (it c)
let write ?ordered ?collation c = Burrow_db.write ?ordered ?collation (it c)

let find_and_update ?sort ?fields ?filters ?upsert ?after ?collation c =
  Burrow_db.find_and_update ?sort ?fields ?filters ?upsert ?after ?collation (it c)

let find_and_remove ?sort ?fields ?collation c = Burrow_db.find_and_remove ?sort ?fields ?collation (it c)
let find c = Burrow_db.find (it c)
let find_one c = Burrow_db.find_one (it c)
let iter ?size c = Burrow_db.iter ?size (it c)
let count ?collation c = Burrow_db.count ?collation (it c)
let estimated_count c = Burrow_db.estimated_count (it c)
let aggregate ?collation c = Burrow_db.aggregate ?collation (it c)
let iter_aggregate ?size ?collation c = Burrow_db.iter_aggregate ?size ?collation (it c)
let distinct ?collation c = Burrow_db.distinct ?collation (it c)
let observe_changes c = Burrow_db.observe_changes (it c)
let observe c = Burrow_db.observe (it c)
let observe_count ?collation c = Burrow_db.observe_count ?collation (it c)
let watch c = Burrow_db.watch (it c)
let fence c = Burrow_db.fence (it c)
let ensure_index ?partial ?expire_after ?options ?collation ?name ?unique ?sparse c =
  Burrow_db.ensure_index ?partial ?expire_after ?options ?collation ?name ?unique ?sparse (it c)
let drop_index c = Burrow_db.drop_index (it c)
let index_names c = Burrow_db.index_names (it c)
let ensure_collation c = Burrow_db.ensure_collation (it c)
let ensure_validator c = Burrow_db.ensure_validator (it c)
