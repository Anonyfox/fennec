(* A room — every den gets one. Created by any signed-in fox, listed live for all of them. [last_at] is
   when its newest message was sent: against a fox's own read stamp ([Read]) it lights the unread
   badge, with no message counting and no per-room message subscription. *)
type t = {
  id : string;
  name : string;  [@trim] [@non_empty] [@max_len 32]
  created_at : float;
  last_at : float;
}
[@@deriving collection ~name:"rooms"]

let () = [%index name]

(* the one spelling of a den's name — lowercase words joined by '-' ("Fox Hole " → "fox-hole");
   shared by the create method and the sidebar, so the optimistic guess and the server agree *)
let slug s =
  String.split_on_char ' ' (String.lowercase_ascii (String.trim s))
  |> List.filter (( <> ) "")
  |> String.concat "-"
