(* A packmate — one row of a pack's roster, as the tool shows it: who (their handle, for avatars and the
   assignee picker) and their role. Membership itself is decided by accounts (workflows/team.ml writes
   both in one transaction); this is its published read model, carrying nothing private — no email, no
   account fields — so it is safe to sync to every member's browser.

     alpha    the owner: members, plan, settings, the danger zone — and everything a builder does
     builder  boards, columns, cards
     scout    reads everything, changes nothing *)

type role = Alpha | Builder | Scout [@@deriving model]

type t = {
  id : string;
  pack : string;
  user : string;
  handle : string;
  role : role;
  joined_at : float;
}
[@@deriving collection ~name:"mates"]

let () = [%index pack; user]

let roles = [ Alpha; Builder; Scout ]
let role_slug = function Alpha -> "alpha" | Builder -> "builder" | Scout -> "scout"
let role_of_slug s = List.find_opt (fun r -> role_slug r = s) roles
let role_label = function Alpha -> "Alpha" | Builder -> "Builder" | Scout -> "Scout"

let role_blurb = function
  | Alpha -> "runs the pack: members, plan, settings"
  | Builder -> "builds: boards, columns, cards"
  | Scout -> "watches: reads everything, changes nothing"

(* may this role change the boards? (the server decides the same through the RBAC policy) *)
let builds = function Alpha | Builder -> true | Scout -> false
