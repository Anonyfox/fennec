(* Who is looking at a handler page — the same reading of the request the board's pages do (the
   handlers render the board's Chrome themselves). *)


let face () : Site_nav.face =
  match Access.face_of (Fennec.Accounts.me ()) with Guest -> Guest | Seeker -> Seeker | Employer -> Employer | Moderator -> Moderator

let who () = match Fennec.Accounts.me () with Some u -> Access.label_of u | None -> ""

(* the value an input shows: what was just typed (a re-render after an error), else the stored value *)
let value (f : Fennec.Fur.Form.ctx) name stored = match Fennec.Fur.Form.value f name with "" -> stored | typed -> typed

let encode = Paw.Http.percent_encode
