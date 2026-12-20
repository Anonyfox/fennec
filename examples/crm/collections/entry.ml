(* One line of a den's timeline — its memory. Notes are written by people (formatted with mdlite.ml);
   everything else is written by the app itself as a reaction to what happened (workflows/timeline.ml):
   a den added, a deal moving stage, a den changing hands, an import, a stale nudge. Newest first. *)

type kind = Note | Created | Stage | Assign | Import | Nudge [@@deriving model]

type t = {
  id : string;
  den : string;
  at : float;
  who : string;
  kind : kind;
  text : string; [@trim] [@non_empty "Write something first"] [@max_len (2000, "Keep a note under 2000 characters")]
  batch : string;
}
[@@deriving collection ~name:"timeline"]

let () = [%index den; at; batch]

let kind_slug = function
  | Note -> "note" | Created -> "created" | Stage -> "stage" | Assign -> "assign" | Import -> "import" | Nudge -> "nudge"
