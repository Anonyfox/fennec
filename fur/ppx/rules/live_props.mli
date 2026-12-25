(** Props that stay alive: a component that is kept gets the new ones of its parent.

    [let make ~title ~count () = setup in markup] becomes

    {[
      let make ~title ~count () =
        Fur.props ~eq:same (title, count) (fun __fur_props ->
            setup;
            fun () -> let title, count = Fur.get __fur_props in markup)
    ]}

    and each function in the setup, a handler or a helper, reads them again in the same way when it is called. The setup itself
    runs once: a value that it makes of a prop is that of the start. A prop's name that is bound anew in between has its new
    meaning from there. *)

open Ppxlib

(** The names of the props that these parameters bring. *)
val of_params : function_param list -> string list

(** [read_again ~props ~visible e] is [e] with the props as they are then; [visible] are those whose name was not bound anew. *)
val read_again : props:string list -> visible:string list -> expression -> expression

(** Does that in every function that an expression of the setup has. *)
val in_functions : props:string list -> visible:string list -> expression -> expression

(** The same in a [let] of the setup. Also gives the names that are still the props' after it. *)
val in_bindings : props:string list -> visible:string list -> rec_flag -> value_binding list -> string list * value_binding list

(** Puts {!Fur.props} around the body of a component that has some. *)
val feed : props:string list -> expression -> expression
