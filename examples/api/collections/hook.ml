(* Where the clicks of a key are reported. *)

type t = {
  id : string;
  key_id : string;
  url : string; [@trim] [@non_empty] [@url] [@max_len 2048]
  secret : string;  (* what each delivery is signed with, so it has to be known here, unlike a key *)
  every_n : int; [@min 1]  (* every so many clicks *)
  created_at : string;
}
[@@deriving collection ~name:"hooks"]

let () = [%index key_id]
