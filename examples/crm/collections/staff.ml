(* The staff roster — who works the book and in which role, as the tables and pickers show it (the owner
   filter, the reassign picker). Authorization itself is accounts' (workflows/access.ml, the RBAC policy);
   this is its published read model, carrying nothing private, so every signed-in browser gets it.

     manager  the whole book: reassigns, imports, edits any den
     rep      their own patch: their dens, their deals, their notes
     viewer   reads the whole book, changes nothing *)

type role = Manager | Rep | Viewer [@@deriving model]

type t = { id : string; handle : string; role : role } [@@deriving collection ~name:"staff"]

let roles = [ Manager; Rep; Viewer ]
let role_slug = function Manager -> "manager" | Rep -> "rep" | Viewer -> "viewer"
let role_of_slug s = List.find_opt (fun r -> role_slug r = s) roles
let role_label = function Manager -> "Manager" | Rep -> "Rep" | Viewer -> "Viewer"

(* who sees the whole book (the rest see their own patch) *)
let sees_all = function Manager | Viewer -> true | Rep -> false

(* who may own dens and deals *)
let owns = function Manager | Rep -> true | Viewer -> false
