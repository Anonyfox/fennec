(* An organization — the employer side's profile. Every employer account owns exactly one (created when
   they join); its listings carry its id, and a snapshot of its name for the cards and search. [contact]
   is where applications and moderation news are emailed. *)

type t = {
  id : string;
  slug : string; [@slug]
  name : string; [@trim] [@non_empty] [@max_len 80]
  about : string; [@trim] [@max_len 2000]
  website : string; [@trim] [@max_len 200]
  contact : string; [@trim] [@email]
  owner : string;
  created_at : float;
}
[@@deriving collection ~name:"orgs"]

let () = [%index unique slug; unique owner]
