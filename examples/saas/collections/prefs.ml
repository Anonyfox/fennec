(* A person's own settings — today one switch: the Monday digest. [id] is their user id; no row means the
   defaults (digest on). *)

type t = { id : string; weekly_digest : bool } [@@deriving collection ~name:"prefs"]
