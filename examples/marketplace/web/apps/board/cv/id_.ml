(* A CV, for the one employer who may read it. Nobody else learns that there is one. *)
let access = may Access.post

let get ~id conn =
  match Applying.cv_for ~uid:(Accounts.signed_in ~conn ()) id with
  | Some (a, bytes) -> Paw.download ~content_type:a.cv_type ~filename:a.cv_name bytes (Conn.set_header conn "cache-control" "private, no-store")
  | None -> Fennec.not_found ()
