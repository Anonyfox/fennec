(** A file of web/publications/, [web/publications/cards_of_board.ml]: what a component watches live.

    {[
      let access ~board = Access.member ~board                                    (* who may *)
      let query ~(board : string) = Card.query ~where:Card.([%q board = board]) ~sort:Card.([%sort rank asc]) ()
      let visible member = if Access.sees_all member then [] else Card.([%q hidden = false])
      let show member (card : Card.t) = if Access.sees_costs member then card else { card with cost = 0 }
    ]}

    In a component it is [Cards_of_board.live ~board]. The browser has [query] alone; the others are the server's, and the last two need not be there.
    What [access] and [visible] read is watched while somebody has it open: with another role they have at once what that one may see. *)

open Ppxlib

val lower : browser:bool -> structure -> structure

(** What of it is for other files of the browser. *)
val of_the_browser : string list
