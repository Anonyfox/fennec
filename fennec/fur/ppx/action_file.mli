(** [let%action remove ~user () (role : Mate.role) = …] in a file of web/handlers/: what one of its buttons does, beside the button.

    Under its name stands its link then, for the view and for both sides, with the arguments that have a label. What it does is the server's: the
    browser's copy has neither it nor what only it uses. *)

open Ppxlib

(** The file with each action as its link, and what each does with a request. *)
val lower : browser:bool -> structure -> structure * expression list

(** What answers for the whole file: the page's own [serve], behind {!Fennec_web.Form.acting} if there are actions. *)
val around : chrome:(arg_label * expression) list -> expression list -> expression -> expression
