(* A packmate — one row of a pack's roster, as the tool shows it: who (their handle, for avatars and the
   assignee picker) and their role. Membership itself is decided by accounts (workflows/team.ml writes
   both in one transaction); this is its published read model, carrying nothing private — no email, no
   account fields — so it is safe to sync to every member's browser.

     alpha    the owner: members, plan, settings, the danger zone — and everything a builder does
     builder  boards, columns, cards
     scout    reads everything, changes nothing *)

type role = Alpha | Builder | Scout [@@deriving model]

let%test "the form of the members posts a role as it is stored" =
  List.for_all (fun role -> Sift.encode_json role_codec role = Printf.sprintf "%S" (role_slug role)) roles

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

(* a pack's members *)
let of_pack = Pulse.Publication.define "pack.mates" ~params:(Sift.a1 Sift.string)

let role_blurb = function
  | Alpha -> "runs the pack: members, plan, settings"
  | Builder -> "builds: boards, columns, cards"
  | Scout -> "watches: reads everything, changes nothing"

(* may this role change the boards? (the server decides the same through the RBAC policy) *)
let builds = function Alpha | Builder -> true | Scout -> false
