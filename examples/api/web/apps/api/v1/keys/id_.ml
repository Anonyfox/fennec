let access ~id:_ = Caller.by_root ()

(** revoke a key (403 afterwards) *)
let delete ~id ~conn () =
  match Api_key.(find_one [%q id = id]) with
  | None -> refuse ~status:404 "no such key"
  | Some key ->
    Api_keys.revoke key;
    Conn.text ~status:204 conn ""
