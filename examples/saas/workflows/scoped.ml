(* TENANCY RULE #1 — every pack-scoped read and write goes through this module, so "forgot the pack
   filter" is structurally hard:

   - reads to the browser: [publish] is the ONLY way a pack's data is published. It takes the pack from
     the subscription's first param and publishes nothing unless the caller belongs to it;
   - writes: every workflow starts with [require ~uid pack permission], which answers from accounts (the
     membership and its role, under the one RBAC policy);
   - pages: [paw] guards every /p/<pack>/… route the same way.

   A pack you don't belong to does not exist for you: [Fennec.not_found] — a 404 page or a "Not found"
   method error, never a 403, which would confirm that the pack is there. A member who lacks the
   permission is [Fennec.forbidden], in words they can act on. *)

module Accounts = Fennec.Accounts
module Pulse = Fennec.Pulse

let membership ~uid pack = if uid = "" || pack = "" then None else Accounts.org_membership (Accounts.current ()) ~org_id:pack uid

(* the caller's role in [pack], or None when they are not in it *)
let role ~uid pack = Option.bind (membership ~uid pack) (fun (m : Accounts.Org.membership) -> Access.role_of_name m.role)

let can ~uid pack permission = Accounts.permits ~scope:(Org pack) uid permission

let denial permission =
  if permission = Access.manage then "Only the pack's alpha can do that"
  else if permission = Access.build then "Scouts can look but not change things — ask your alpha for builder rights"
  else "You can't do that here"

(* the caller's role, once they have proven they may do [permission] in [pack] *)
let require ~uid pack permission : Mate.role =
  match role ~uid pack with
  | None -> Fennec.not_found ()
  | Some r -> if can ~uid pack permission then r else Fennec.forbidden (denial permission)

(* publish a pack-scoped collection: [~pack] reads the pack out of the subscription's params, and
   [where params] — which narrows it — is only ever called for a pack the caller belongs to *)
let publish ?sort ?limit (pub : 'p Pulse.Publication.t) ~(pack : 'p -> string) def (where : 'p -> Pulse.Filter.t list) =
  Pulse.publish_with pub def ?sort ?limit ~where:(fun ~user_id params ->
      match user_id with
      | Some uid when membership ~uid (pack params) <> None -> where params
      | _ -> [ Pulse.Filter.none ])

(* /p/<pack>/… — the pack in the URL becomes the request's org context, or it doesn't exist for you *)
let paw : Paw.t =
 fun c ->
  match Paw.Conn.path_names c with
  | "p" :: pack :: _ -> (
    match Accounts.user_id c with
    | None -> c (* the layout sends them to sign in *)
    | Some uid -> (
      match (membership ~uid pack, Accounts.find_org (Accounts.current ()) pack) with
      | Some m, Some org -> Accounts.set_org_context c ~membership:m org
      | _ -> Fennec.not_found ()))
  | _ -> c

(* the pack of the current request — set by [paw] *)
let pack_of c = match Accounts.org c with Some o -> o.id | None -> ""
let role_of c = Option.bind (Accounts.membership c) (fun (m : Accounts.Org.membership) -> Access.role_of_name m.role)
