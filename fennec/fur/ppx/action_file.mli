(** [let%action set_role ~user team (role : Mate.role) = …] in a page: what one of its buttons does, beside the button.

    Under its name stands its link then, for the view and for both sides, with the arguments that have a label. What it does is the server's: the
    browser's copy has neither it nor what only it uses. *)

open Ppxlib

(** The file with each action as its link, and what each does with the request [conn].
    @param at the parts of this address that change: they are in no link, since the link is one of this address *)
val lower : browser:bool -> at:string list -> structure -> structure * expression list

val has_some : structure -> bool

(** The name and the function of an item that is one. *)
val of_item : structure_item -> (string loc * value_binding) option

(** Of a page, for behind its guard: how large a body it takes, if a [submit] or an action of it says [[@max_body]]. *)
val takes : structure -> structure

(** The same of a component, which has an address of its own for them, [/_do/add_to_cart/add]: what stands in front of the component, and the component.
    What its [access] asks for stands in each link beside what the action does. *)
val of_a_component : browser:bool -> structure -> structure * structure

(** The same of a page that its app draws, one without a [load] and a [submit]. Its [guard] knows what they do.
    @param once whether what stands above the [view] is made once, and not with each drawing *)
val of_a_drawn_page : browser:bool -> at:string list -> once:bool -> structure -> structure * structure

(** What answers for the whole file in [frame]: the page's own, behind {!Fennec_web.Form.acting} if there are actions. *)
val around : expression list -> expression -> expression
