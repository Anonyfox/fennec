(** [let%action set_role ~user team (role : Mate.role) = …] in a page: what one of its buttons does, beside the button.

    Under its name stands its link then, for the view and for both sides, with the arguments that have a label. What it does is the server's: the
    browser's copy has neither it nor what only it uses. *)

open Ppxlib

(** The file with each action as its link, and what each does with the request [conn].
    @param at the parts of this address that change: they are in no link, since the link is one of this address *)
val lower : browser:bool -> at:string list -> structure -> structure * expression list

(** What answers for the whole file in [frame]: the page's own, behind {!Fennec_web.Form.acting} if there are actions. *)
val around : expression list -> expression -> expression
