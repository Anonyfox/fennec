(* Who may do what — the RBAC policy, declared once in code and handed to Accounts ([accounts] below).
   The roles are APP-WIDE (Burrowbook is one company's book, not a multi-tenant SaaS):

     permission       manager  rep  viewer
     book.read           ✓      ✓     ✓      sign in, look at the tables
     book.read_all       ✓            ✓      the whole book (a rep sees their own patch)
     book.write          ✓      ✓            dens, deals, notes — a rep only on their own patch
     book.manage         ✓                   reassign, import, edit anyone's den

   Tenancy is ONE rule, applied everywhere through [visible] / [den]: a den a rep doesn't own does not
   exist for them — [Fennec.not_found], so the page is a 404 and a method says "Not found" — never a 403,
   which would confirm it's there. Someone who can see a thing but not change it is [Fennec.forbidden],
   in words they can act on. *)

module Accounts = Fennec.Accounts
module R = Accounts.Roles

let manager = R.Role.v_exn "manager"
let rep = R.Role.v_exn "rep"
let viewer = R.Role.v_exn "viewer"

let read = R.Permission.v_exn "book.read"
let read_all = R.Permission.v_exn "book.read_all"
let write = R.Permission.v_exn "book.write"
let manage = R.Permission.v_exn "book.manage"

let policy =
  R.policy
    [ R.role manager [ read; read_all; write; manage ]; R.role rep [ read; write ]; R.role viewer [ read; read_all ] ]

let%test "the policy is the matrix" =
  let allows role p = R.role_allows policy ~role ~permission:p in
  allows manager read && allows manager read_all && allows manager write && allows manager manage
  && allows rep read && (not (allows rep read_all)) && allows rep write && (not (allows rep manage))
  && allows viewer read && allows viewer read_all && (not (allows viewer write)) && not (allows viewer manage)

(* Burrowbook's accounts setup, declared once: the server and the console both boot with it, so an
   operator's phrase is authorized exactly as a request is *)
let () =
  Accounts.declare
    { Accounts.defaults with
      rbac = Some policy;
      (* staff come and go: a revoked session or a removed account stops working on the NEXT request *)
      session = { Accounts.defaults.session with validate_every_request = true } }

let role_of_staff = function Staff.Manager -> manager | Staff.Rep -> rep | Staff.Viewer -> viewer

let%test "every staff role is a policy role" =
  List.for_all (fun r -> R.Role.name (role_of_staff r) = Staff.role_slug r) Staff.roles

let can uid p = Accounts.permits uid p

let denial p =
  if p == manage then "Only a manager can do that"
  else if p == write then "Viewers can look but not change things — ask a manager for a rep's seat"
  else "You can't do that here"

let require uid p = if not (can uid p) then Fennec.forbidden (denial p)

(* the staff record of a signed-in person, if they are staff at all *)
let staff uid = if uid = "" then None else Staff.find_one Staff.([%q id = uid])

let handle_of uid = match staff uid with Some s -> s.handle | None -> "someone"

(* what an empty owner filter means for [uid]: their own patch, or — for a viewer, who owns nothing —
   the whole book (view.ml) *)
let default_owner uid = match staff uid with Some { role = Viewer; _ } -> "all" | _ -> "me"

(* the dens [uid] may see, as a query: everything, their own, or (not staff) nothing *)
let visible uid = if can uid read_all then [] else if can uid read then Den.([%q owner = uid]) else [ Pulse.Filter.none ]

(* what narrows the rows of somebody who reads the book to their own patch, unless they read all of it *)
let patch uid theirs = if can uid read_all then [] else theirs

let sees uid (d : Den.t) = can uid read_all || (can uid read && d.owner = uid)

(* one den by id — or not found, if it doesn't exist FOR [uid] *)
let den ~uid id =
  match Den.find_one Den.([%q id = id]) with Some d when sees uid d -> d | _ -> Fennec.not_found ()

(* whoever is signed in, if they may read this den *)
let reader_of id =
  let me = Accounts.signed_in () in
  ignore (den ~uid:me id : Den.t);
  me

(* one den [uid] may change: a manager any, a rep their own (another's doesn't exist for them anyway) *)
let writable ~uid id =
  let d = den ~uid id in
  require uid write;
  if not (can uid manage || d.owner = uid) then Fennec.not_found ();
  d
