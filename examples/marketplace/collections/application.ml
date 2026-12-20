(* An application — a seeker's answer to one listing: a note and a CV. The CV bytes live in the app's own
   database (file storage, the [cvs] bucket — never in the web root), keyed from here by [cv]; only the
   listing's employer can download it (server.ml, the /applications/:id/cv route). One application per
   seeker per listing: the unique index makes a double-submit impossible, not just unlikely. *)

type t = {
  id : string;
  listing : string;
  org : string;
  applicant : string;
  name : string; [@trim] [@non_empty] [@max_len 80]
  email : string; [@trim] [@email] [@max_len 120]
  note : string; [@trim] [@max_len 2000]
  cv : string;
  cv_name : string;
  cv_type : string;
  cv_size : int; [@min 0]
  applied_at : float;
}
[@@deriving collection ~name:"applications"]

let () = [%index unique (listing, applicant); org; applicant]

(* "18.4 KB" *)
let size_label n =
  if n < 1024 then Printf.sprintf "%d B" n
  else if n < 1024 * 1024 then Printf.sprintf "%.1f KB" (float_of_int n /. 1024.)
  else Printf.sprintf "%.1f MB" (float_of_int n /. 1048576.)
