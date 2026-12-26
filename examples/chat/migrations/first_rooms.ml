(* There is no chat without a room, so these are there from the first start, in production too. They can be deleted: a migration runs once. *)
let%migration "2026-12-26" =
  List.iter
    (fun name -> ignore (Room.create { id = ""; name; created_at = Unix.gettimeofday (); last_at = 0. }))
    [ "oasis"; "den-building"; "night-howls" ]
