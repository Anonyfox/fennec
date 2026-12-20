(* The request a back-room page is rendering (a STATIC app: pages run on the server only). *)
let notice () =
  match (Fur.query "done", Fur.query "error") with
  | _, Some e -> Some (true, e)
  | Some d, None -> Some (false, d)
  | None, None -> None

let ago (t : float) =
  let tm = Unix.gmtime t in
  Printf.sprintf "%04d-%02d-%02d %02d:%02d" (tm.tm_year + 1900) (tm.tm_mon + 1) tm.tm_mday tm.tm_hour tm.tm_min
