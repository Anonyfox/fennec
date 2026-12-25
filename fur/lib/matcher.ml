(* A path and the patterns it could be of, as Paw's routes have them. *)

type params = (string * string) list
let segments = Paw_path.split
let match_one ~pattern path : params option = Paw_pattern.read (Paw_pattern.of_string pattern) (segments path)
let find routes path = List.find_map (fun (pattern, v) -> Option.map (fun params -> (v, params)) (match_one ~pattern path)) routes
let param (params : params) name = List.assoc_opt name params
