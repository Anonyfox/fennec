(* Draft — the editor's payload for the save_article method: ONLY what the author types. A separate type
   from Article on purpose — a NEW article has no slug or author yet, and Article's codec requires them
   ([@non_empty]); the method fills those in server-side (the permanent slug on first save, the author from
   the signed-in caller, the timestamps). [@@deriving model] gives the isomorphic codec (the wire contract)
   with no collection. [slug] is "" for a new article, or the existing permanent slug on an edit. *)

type t = {
  slug : string;
  title : string;   [@trim] [@non_empty] [@max_len 140]
  body : string;    [@trim]
  tags : string list;
  draft : bool;
}
[@@deriving model]
