(* The request a back-room page is rendering (a STATIC app: pages run on the server only). *)
(* the framework's CSRF hidden field for a hand-written POST form *)
let csrf () = match Paw.Conn.current () with Some c -> Fennec.Fur.Handler.csrf_field c | None -> Fur.text ""

let notice () =
  match (Fur.query "done", Fur.query "error") with
  | _, Some e -> Some (true, e)
  | Some d, None -> Some (false, d)
  | None, None -> None

let ago (t : float) =
  let tm = Unix.gmtime t in
  Printf.sprintf "%04d-%02d-%02d %02d:%02d" (tm.tm_year + 1900) (tm.tm_mon + 1) tm.tm_mday tm.tm_hour tm.tm_min
