(* A key of the API. The key itself is stored nowhere: there is its SHA-256, by which it is found, and its first characters, by which
   its owner knows it. It is random enough that nobody comes from the one to the other. *)

type t = {
  id : string;
  name : string; [@trim] [@non_empty] [@max_len 80]
  prefix : string;
  hash : string;
  created_at : string;
  revoked : bool;  (* it stays, so that one can see that there was one, and its caller is told 403 and not 401 *)
}
[@@deriving collection ~name:"keys"]

let () = [%index unique hash]
