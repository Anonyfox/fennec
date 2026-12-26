(* A short link. *)

type t = {
  id : string;
  slug : string; [@trim] [@slug] [@max_len 64]
  url : string; [@trim] [@non_empty] [@url] [@max_len 2048]
  key_id : string;  (* whose it is: the webhooks of this key hear of its clicks *)
  created_at : string;
  clicks : int;
  last_click : string;  (* "" if there was none *)
  deleted : bool;  (* it stays, and its slug with it: with a new target, all links that are out there would lead somewhere else *)
}
[@@deriving collection ~name:"trails"]

let () = [%index unique slug]
