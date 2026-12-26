(* Who is calling. Below /v1 that is an API key, and for the keys themselves whoever has the root token of TRAILS_ROOT_TOKEN. *)

(* Without the variable nobody has it, except on a developer's machine. *)
let root_token =
  match Sys.getenv_opt "TRAILS_ROOT_TOKEN" with Some token when token <> "" -> Some token | _ -> if Fennec.is_dev then Some "trl_root_dev" else None

let refuse realm why = Fennec.refuse ~status:401 ~headers:[ ("www-authenticate", Printf.sprintf "Bearer realm=%S" realm) ] why
let token () = Option.bind (Paw.Conn.current ()) Paw.bearer

let by_root () =
  match (root_token, token ()) with
  | Some root, Some token when Paw.Token.same token root -> ()
  | _ -> refuse "trails-root" "root token required"

let by_key () =
  match Option.map Api_keys.of_token (token ()) with
  | None -> refuse "trails" "missing bearer token"
  | Some None -> refuse "trails" "unknown API key"
  | Some (Some { revoked = true; _ }) -> Fennec.forbidden "API key revoked"
  | Some (Some key) -> key

(* The trail that this key has laid. Of another one's it hears as little as of one that never was. *)
let own_trail slug =
  let key = by_key () in
  let trail = Outside.found slug in
  if trail.key_id = key.id then trail else Fennec.refuse ~status:404 "no such trail"
