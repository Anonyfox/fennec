(** How a function of a page or an address is called: with what it asks for.

    [~id] is a part of the address and [~conn] the connection, both only if the function wants them. Its first plain argument is what [access] has
    proved, and what comes behind that is the function's own: what was sent, for a [submit]. *)

open Ppxlib

(** What one kind of function gets. [usage] is how to write it, for whoever wrote it in another way. *)
type t = { name : string; plain : expression list; conn : bool; usage : string }

(** Whether it is written as a function. Anything else is one that somebody else made. *)
val is_function : expression -> bool

(** A part of the address by its name; an error if this address has none.
    @param at the parts that it has
    @param of_ who asks
    @param from what has it, the request [conn] without a word *)
val part : ?from:(string -> expression) -> at:string list -> of_:string -> string * location -> expression

(** Whether the plain argument is the connection by its name, which has a label. *)
val refuse_connection : name:string -> usage:string -> pattern -> unit

(** The call of what is bound to its [name].
    @param in_the_page where a page that is only drawn has a part of its address from, instead of the request *)
val call : ?in_the_page:(string -> expression) -> at:string list -> t -> expression -> expression

(** How many plain arguments it is written with. *)
val plain_arguments : expression -> int

(** The same function, with the type of its first plain argument known from [from], a function over functions like [Fennec.Who.given proof]. *)
val typed : from:expression -> expression -> expression
