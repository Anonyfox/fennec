(* "I'm looking at this board": every 15 s while it is open. One row per person and board (its id is both, so a beat is one upsert). The
   server sweeps those that nobody refreshed. *)
let access ~pack = Here.may Access.view pack

let call ~pack:(_ : string) ~(board : string) (here : Here.t) : unit =
  let pack = here.pack.id and user = here.me in
  if (Boards.get board).pack <> pack then not_found ();
  let handle = match Team.mate pack user with Some m -> m.handle | None -> Access.handle_of user in
  ignore (Presence.save { id = user ^ "@" ^ board; pack; board; user; handle; seen = Fur.now () })
