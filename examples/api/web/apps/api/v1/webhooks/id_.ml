let access = Caller.by_key

(** remove a webhook *)
let[@limit 20, 10.] delete ~id ~conn key =
  let key_id = key.id in
  match Hook.(find_one [%q key_id = key_id && id = id]) with
  | None -> refuse ~status:404 "no such webhook"
  | Some hook ->
    Hook.delete hook;
    Conn.text ~status:204 conn ""
