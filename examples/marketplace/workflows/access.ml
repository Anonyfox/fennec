(* Who may do what — the RBAC policy, declared once in code and handed to Accounts (server.ml), so every
   guard (Accounts.require_permission on a route, [can] in a workflow) asks the SAME table:

     permission         seeker  employer  moderator
     jobs.apply           ✓
     jobs.save_search     ✓
     jobs.post                     ✓
     jobs.moderate                           ✓

   A guest can browse, search, read a listing and report it — nothing else. Owning a listing (being its
   org's owner) is data, not a role: [owns] checks it, and the transitions demand it for employer moves. *)

module Accounts = Fennec.Accounts
module R = Accounts.Roles

let seeker = R.Role.v_exn "seeker"
let employer = R.Role.v_exn "employer"
let moderator = R.Role.v_exn "moderator"

let apply = R.Permission.v_exn "jobs.apply"
let save_search = R.Permission.v_exn "jobs.save_search"
let post = R.Permission.v_exn "jobs.post"
let moderate = R.Permission.v_exn "jobs.moderate"

let policy =
  R.policy [ R.role seeker [ apply; save_search ]; R.role employer [ post ]; R.role moderator [ moderate ] ]

let%test "the policy is the matrix: each role holds exactly its own permissions" =
  let allows role p = R.role_allows policy ~role ~permission:p in
  allows seeker apply && allows seeker save_search && (not (allows seeker post)) && not (allows seeker moderate)
  && allows employer post && (not (allows employer apply)) && not (allows employer moderate)
  && allows moderator moderate && (not (allows moderator post)) && not (allows moderator apply)

(* Denhunt's accounts setup, declared once: the server and the console both boot with it, so a console
   phrase is authorized exactly as a request is *)
let () = Accounts.declare { Accounts.defaults with rbac = Some policy }

let can uid permission = Accounts.permits uid permission

(* the face a signed-in person sees — the board's nav and pages adapt to it *)
type face = Guest | Seeker | Employer | Moderator

let face_of = function
  | None -> Guest
  | Some uid ->
    if can uid moderate then Moderator else if can uid post then Employer else if can uid apply then Seeker else Guest

let user uid = match Accounts.find_user (Accounts.current ()) (Accounts.By_id uid) with Ok u -> u | Error _ -> None

let email_of uid =
  match user uid with Some { Accounts.emails = e :: _; _ } -> e.address | _ -> ""

(* how a person is named in the audit trail: their username, else their email *)
let label_of uid =
  match user uid with
  | Some { Accounts.username = Some n; _ } -> n
  | Some { Accounts.emails = e :: _; _ } -> e.address
  | _ -> "someone"

(* the employer's org, if this person has one *)
let org_of uid = Org.find_one Org.([%q owner = uid])

(* does [uid] own the org [org] — may they act on its listings and read its applications? *)
let owns uid org = match org_of uid with Some (o : Org.t) -> o.id = org | None -> false

(* the employer's own den; anybody else's is not there for them *)
let own_den uid ~id =
  match Listing.find_one Listing.([%q id = id]) with Some l when owns uid l.org -> l | _ -> Fennec.not_found ()

(* who hears of what happens to the listings of an org *)
let contact org tell =
  match Org.find_one Org.([%q id = org]) with Some ({ contact; _ } : Org.t) when contact <> "" -> tell (Fennec.Mail.Address.v contact) | _ -> ()
