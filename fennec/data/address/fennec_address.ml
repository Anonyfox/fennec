module Url = Burrow_core.Url

let variable = "MONGO_URL"
let memory = ":memory:"
let default_db = "fennec"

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

let current () = read (env variable)
let mistake () = match current () with Missing why when is_set () -> Some why | Missing _ | At _ -> None

let%test "a server's address without a database means fennec's" = read (Some "mongodb://h:1/?tls=true") = At (Mongo { uri = "mongodb://h:1/?tls=true"; db = "fennec" })
let%test "one with a database means that" = match read (Some "mongodb://h/shop") with At (Mongo { db; _ }) -> db = "shop" | _ -> false
let%test "a mistake is no database" = match read (Some "postgres://h") with Missing _ -> true | At _ -> false
