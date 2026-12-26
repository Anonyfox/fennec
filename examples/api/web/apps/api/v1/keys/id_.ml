let access = Caller.by_root

(** revoke a key (403 afterwards) *)
let delete ~id ~conn () =
  match Api_key.(find_one [%q id = id]) with
  | None -> Respond.error ~status:404 conn "no such key"
  | Some key ->
    Api_keys.revoke key;
    Conn.text ~status:204 conn ""
