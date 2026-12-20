(* Who may do what — the RBAC policy, declared once in code and handed to Accounts ([accounts] below). The roles
   are ORG-SCOPED: a person is an alpha in their own pack and maybe a scout in another, so every check
   asks in the pack's scope (Accounts.can_in ~scope:(Org pack), through scoped.ml).

     permission     alpha  builder  scout
     pack.view        ✓       ✓       ✓
     pack.build       ✓       ✓
     pack.manage      ✓

   Nobody holds an app-wide role: Packboard has no staff console, so there is no global grant to leak. *)

module Accounts = Fennec.Accounts
module R = Accounts.Roles

let alpha = R.Role.v_exn "alpha"
let builder = R.Role.v_exn "builder"
let scout = R.Role.v_exn "scout"

let view = R.Permission.v_exn "pack.view"
let build = R.Permission.v_exn "pack.build"
let manage = R.Permission.v_exn "pack.manage"

let policy = R.policy [ R.role alpha [ view; build; manage ]; R.role builder [ view; build ]; R.role scout [ view ] ]

(* Packboard's accounts setup — the ONE value both entry points boot with: the server (server.ml) and the
   console (console.ml), so an operator's phrase is authorized exactly as a request is. *)
let accounts =
  { Accounts.defaults with
    rbac = Some policy;
    (* a team tool: signing out, a revoked session, a deleted account stop working on the NEXT request —
       one indexed read per request instead of the signed cookie's zero-read fast path *)
    session = { Accounts.defaults.session with validate_every_request = true } }

(* the accounts membership role for a roster role, and back *)
let role_name (r : Mate.role) = Mate.role_slug r
let role_of_name s = Mate.role_of_slug s

let user uid = match Accounts.find_user (Accounts.current ()) (Accounts.By_id uid) with Ok u -> u | Error _ -> None

let email_of uid = match user uid with Some { Accounts.emails = e :: _; _ } -> e.address | _ -> ""

(* how a person is named in the tool: their username, else the part of their email before the @ *)
let handle_of uid =
  match user uid with
  | Some { Accounts.username = Some n; _ } -> n
  | Some { Accounts.emails = e :: _; _ } -> List.hd (String.split_on_char '@' e.address)
  | _ -> "someone"

let%test "the policy is the matrix: alpha manages, builders build, scouts only look" =
  let allows role p = R.role_allows policy ~role ~permission:p in
  allows alpha view && allows alpha build && allows alpha manage
  && allows builder view && allows builder build && (not (allows builder manage))
  && allows scout view && (not (allows scout build)) && not (allows scout manage)

let%test "every roster role is a policy role, by the same name" =
  List.for_all (fun r -> R.Role.name (R.Role.v_exn (role_name r)) = role_name r && role_of_name (role_name r) = Some r) Mate.roles
