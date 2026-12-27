open Ppxlib

(** [t "Hello {name}" ~name], what an app says in the language of whoever reads it, becomes a call of {!Fennec_texts}. Only [t] with a text in quotes is
    one, so a value may be called [t] as before. *)
val lower : structure -> structure

(** Whether anything in it is said that way, before or after {!lower}. *)
val is_in : expression -> bool

(** A text that is made when the program starts has no reader yet: it would stay in the language of the code. Asked of what is lowered. *)
val refuse_at_the_start : structure -> unit
