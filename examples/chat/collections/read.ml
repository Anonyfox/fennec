(* How far a fox has read a room: one row per (user, room), stamped when the room is open and new
   messages arrive. The publication [My_reads] sends a fox only their OWN rows, so the client's cache
   holds exactly "my read stamps" — the unread badge is [room.last_at > my stamp]. *)
type t = {
  id : string;
  user : string;
  room : string;
  at : float;
}
[@@deriving collection ~name:"reads"]

let () = [%index user]

(* "[user] has read [room] up to [at]" — never moves a stamp backwards. On the server pass the
   caller's [user]; in an optimistic slot omit it (the client's cache holds only the caller's own rows,
   so the room alone finds the row; the guess carries user "" until the server's copy replaces it). *)
let stamp ?user room at =
  let r = room in
  let mine =
    match user with
    | Some u -> find_one [%q user = u && room = r]
    | None -> find_one [%q room = r]
  in
  match mine with
  | Some rd -> if at > rd.at then ignore (save { rd with at })
  | None -> ignore (create { id = ""; user = Option.value user ~default:""; room; at })
