(* Every move of an order; the state machine (Transitions.next) decides what is legal. *)
let access = signed_in

let post ~id ~conn _shopkeeper =
  let back ?flash ?alert () = Fennec.Fur.Handler.redirect ~status:303 ?flash ?alert conn (Paths.Backroom.orders_id ~id) in
  match Option.bind (Conn.body_param conn "action") Transitions.action_of_slug with
  | None -> back ~alert:"Unknown action" ()
  | Some a -> (
    match Transitions.apply id a with
    | o -> back ~flash:("Now " ^ Order.status_label o.status) ()
    | exception Transitions.Illegal (s, _) -> back ~alert:("Not possible from " ^ Order.status_label s ^ " — someone got there first?") ())
