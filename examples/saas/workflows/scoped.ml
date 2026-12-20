(* TENANCY RULE #1 — every pack-scoped read and write goes through this module, so "forgot the pack
   filter" is structurally hard:

   - reads to the browser: [publish] is the ONLY way a pack's data is published. It takes the pack from
     the subscription's first param and publishes nothing unless the caller belongs to it;
   - writes: every workflow starts with [require ~uid pack permission], which answers from accounts (the
     membership and its role, under the one RBAC policy);
   - pages: [paw] guards every /p/<pack>/… route the same way.

   A pack you don't belong to does not exist for you: [Hidden] becomes a 404 page or a "not found" method
   error — never a 403, which would confirm that the pack is there. A member who lacks the permission gets
   [Denied], with words they can act on. *)

module Accounts = Fennec.Accounts
module Pulse = Fennec_pulse_app

exception Hidden
exception Denied of string

let membership ~uid pack = if uid = "" || pack = "" then None else Accounts.org_membership (Accounts.current ()) ~org_id:pack uid

(* the caller's role in [pack], or None when they are not in it *)
let role ~uid pack = Option.bind (membership ~uid pack) (fun (m : Accounts.Org.membership) -> Access.role_of_name m.role)

let can ~uid pack permission = Accounts.can_in (Accounts.current ()) uid ~scope:(Accounts.Org pack) permission = Ok true

let denial permission =
  if permission = Access.manage then "Only the pack's alpha can do that"
  else if permission = Access.build then "Scouts can look but not change things — ask your alpha for builder rights"
  else "You can't do that here"

(* the caller's role, once they have proven they may do [permission] in [pack] *)
let require ~uid pack permission : Mate.role =
  match role ~uid pack with
  | None -> raise Hidden
  | Some r -> if can ~uid pack permission then r else raise (Denied (denial permission))

(* matches no document: what a non-member's subscription receives *)
let nothing = [ Filter.raw (Bson.doc [ ("_id", Bson.doc [ ("$exists", Bson.Bool false) ]) ]) ]

(* publish a pack-scoped collection: [where ~pack rest] narrows it (rest = the subscription's other
   params) and is only ever called for a pack the caller belongs to *)
let publish ?sort ?limit ~name def (where : pack:string -> Bson.t list -> Filter.t list) =
  Pulse.publish def ~name ?sort ?limit ~where:(fun ~user_id params ->
      match (user_id, params) with
      | Some uid, Bson.String pack :: rest when membership ~uid pack <> None -> where ~pack rest
      | _ -> nothing)

(* what a pack you aren't in looks like: the same page as one that doesn't exist *)
let not_found_page =
  {|<!doctype html><html lang="en"><head><meta charset="utf-8"><meta name="viewport" content="width=device-width, initial-scale=1"><title>Not found — Packboard</title><link rel="stylesheet" href="/_apps/door/main.css"></head><body><main class="card-page notfound"><h1>Not found</h1><p>Nothing here — or nothing you're part of.</p><a href="/">← back to your packs</a></main></body></html>|}

(* /p/<pack>/… — the pack in the URL becomes the request's org context, or the route is a 404 *)
let paw : Paw.t =
 fun c ->
  match String.split_on_char '/' (Paw.Conn.path c) with
  | "" :: "p" :: pack :: _ -> (
    let uid = Option.value (Accounts.user_id c) ~default:"" in
    match (membership ~uid pack, Accounts.find_org (Accounts.current ()) pack) with
    | Some m, Some org -> Accounts.set_org_context c ~membership:m org
    | _ -> Paw.Conn.html ~status:404 c not_found_page)
  | _ -> c

(* the pack of the current request — set by [paw] *)
let pack_of c = match Accounts.org c with Some o -> o.id | None -> ""
let role_of c = Option.bind (Accounts.membership c) (fun (m : Accounts.Org.membership) -> Access.role_of_name m.role)
