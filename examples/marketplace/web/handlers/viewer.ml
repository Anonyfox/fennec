(* Who is looking at a handler page — the same reading of the request the board's pages do (the
   handlers render the board's Chrome themselves). *)


let face () : Site_nav.face =
  match Access.face_of (Fennec.Accounts.me ()) with Guest -> Guest | Seeker -> Seeker | Employer -> Employer | Moderator -> Moderator

let who () = match Fennec.Accounts.me () with Some u -> Access.label_of u | None -> ""


let encode = Paw.Http.percent_encode
