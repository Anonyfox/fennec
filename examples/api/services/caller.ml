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

(* what an address says with [let access]. {!known} has refused the others before, with the answer that a program expects *)
let by_key () = match Option.bind (Paw.Conn.current ()) (fun conn -> Paw.Conn.get conn key) with Some key -> key | None -> Fennec.forbidden "missing bearer token"

let has_root conn = match (root_token, Paw.bearer conn) with Some root, Some token -> Paw.Token.same token root | _ -> false
let by_root () = if not (Option.fold (Paw.Conn.current ()) ~none:false ~some:has_root) then Fennec.forbidden "root token required"

let%test "without its key an address is closed, also where nobody has asked before" =
  let closed access = Paw.Conn.with_current (Paw.Conn.make (Paw.Http.make_request ~meth:GET ~path:"/v1/trails" ())) (fun () ->
    match access () with () -> false | exception Fennec.Fur.Forbidden _ -> true) in
  closed (fun () -> ignore (by_key ())) && closed by_root

let refuse realm conn why = Fennec.Fur.Respond.error ~status:401 ~headers:[ ("www-authenticate", Printf.sprintf "Bearer realm=%S" realm) ] conn why

let known conn =
  match (needed (Paw.Conn.path conn), Paw.bearer conn) with
  | Nothing, _ -> conn
  | Root_token, _ when has_root conn -> conn
  | Root_token, _ -> refuse "trails-root" conn "root token required"
  | Key, None -> refuse "trails" conn "missing bearer token"
  | Key, Some token -> (
    match Api_keys.of_token token with
    | None -> refuse "trails" conn "unknown API key"
    | Some { revoked = true; _ } -> Fennec.Fur.Respond.error ~status:403 conn "API key revoked"
    | Some of_caller -> Paw.Conn.assign conn key of_caller)
