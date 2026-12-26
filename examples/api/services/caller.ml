(* Who is calling. Below /v1 that is an API key, and for the keys themselves whoever has the root token of TRAILS_ROOT_TOKEN. *)

type needed = Root_token | Key | Nothing

let needed path =
  if String.starts_with ~prefix:"/v1/keys" path then Root_token else if String.starts_with ~prefix:"/v1/" path then Key else Nothing

let%test "everything below /v1 is closed, and what is new there too" =
  List.map needed [ "/v1/keys"; "/v1/keys/7"; "/v1/trails"; "/v1/whatever"; "/v1"; "/t/den"; "/healthz" ]
  = [ Root_token; Root_token; Key; Key; Nothing; Nothing; Nothing ]

(* Without the variable nobody has it, except on a developer's machine. *)
let root_token =
  match Sys.getenv_opt "TRAILS_ROOT_TOKEN" with Some token when token <> "" -> Some token | _ -> if Fennec.is_dev then Some "trl_root_dev" else None

let key : Api_key.t Paw.Assigns.key = Paw.Assigns.key "api_key"
let key_id conn = (Paw.Conn.get_exn conn key).id

let refuse realm conn why = Fennec.Fur.Respond.error ~status:401 ~headers:[ ("www-authenticate", Printf.sprintf "Bearer realm=%S" realm) ] conn why

let known conn =
  match (needed (Paw.Conn.path conn), Paw.bearer conn) with
  | Nothing, _ -> conn
  | Root_token, Some token when Option.fold root_token ~none:false ~some:(Paw.Token.same token) -> conn
  | Root_token, _ -> refuse "trails-root" conn "root token required"
  | Key, None -> refuse "trails" conn "missing bearer token"
  | Key, Some token -> (
    match Api_keys.of_token token with
    | None -> refuse "trails" conn "unknown API key"
    | Some { revoked = true; _ } -> Fennec.Fur.Respond.error ~status:403 conn "API key revoked"
    | Some of_caller -> Paw.Conn.assign conn key of_caller)
