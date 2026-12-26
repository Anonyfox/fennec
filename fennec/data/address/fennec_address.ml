module Url = Burrow_core.Url

let variable = "MONGO_URL"
let memory = ":memory:"
let default_db = "fennec"

(* a folder may have any name, and in an address these two mean something *)
let on_disk ?port folder =
  let escaped = String.concat "%3F" (String.split_on_char '?' (String.concat "%25" (String.split_on_char '%' folder))) in
  "burrow://" ^ Option.fold ~none:"" ~some:(Printf.sprintf "localhost:%d") port ^ escaped

type t = Missing of string | At of Url.t

let env name = match Option.map String.trim (Sys.getenv_opt name) with Some "" | None -> None | set -> set
let is_set () = env variable <> None

let not_set =
  "MONGO_URL is not set, so there is no database. Set it to burrow:///abs/path for the one in this process, mongodb://… for a server, \
   or :memory: for tests. (`fennec dev` sets it to the first.)"

(* whether the address itself names a database *)
let names_db uri =
  let after = List.nth (String.split_on_char '/' (List.hd (String.split_on_char '?' uri))) in
  match after 3 with "" | (exception Failure _) -> false | _ -> true

let read = function
  | None -> Missing not_set
  | Some address -> (
    match Url.parse address with
    | Error why -> Missing (Printf.sprintf "MONGO_URL does not work: %s" why)
    | Ok (Mongo { uri; _ }) when not (names_db uri) -> At (Mongo { uri; db = Option.value (env "FENNEC_DB") ~default:default_db })
    | Ok url -> At url)

let%test "a server's address without a database means fennec's" = read (Some "mongodb://h:1/?tls=true") = At (Mongo { uri = "mongodb://h:1/?tls=true"; db = "fennec" })
let%test "one with a database means that" = match read (Some "mongodb://h/shop") with At (Mongo { db; _ }) -> db = "shop" | _ -> false
let%test "a mistake is no database" = match read (Some "postgres://h") with Missing _ -> true | At _ -> false

let%test "a folder of any name is found again by its address" =
  let folder = "/home/ä b/100%41 of what?/x=1&y#z/.fennec/db/4000/fennec" in
  let is_it port = match read (Some (on_disk ?port folder)) with At (Burrow { dir; db; endpoint; _ }) -> Filename.concat dir db = folder && Option.map (fun (e : Url.endpoint) -> e.port) endpoint = port | _ -> false in
  is_it None && is_it (Some 27018)

let current () = read (env variable)
let mistake () = match current () with Missing why when is_set () -> Some why | Missing _ | At _ -> None
