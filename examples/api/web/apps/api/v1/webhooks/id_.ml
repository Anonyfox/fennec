let access = Caller.by_key

(** remove a webhook *)
let delete ~id conn =
  let key_id = Caller.key_id conn in
  match Hook.(find_one [%q key_id = key_id && id = id]) with
  | None -> Respond.error ~status:404 conn "no such webhook"
  | Some hook ->
    Hook.delete hook;
    Conn.text ~status:204 conn ""
