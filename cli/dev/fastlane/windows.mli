(** Whose save it was, when several agents and a person work in one project.

    A call of a tool is open from the hook before it to the hook after it. What a call has named is its session's, whoever else is at work; what no call
    has named is of all the calls that are open and have named nothing, as a shell does. *)

type t

(** One save. Who made it can become known after it was compiled. *)
type change

val create : unit -> t
val file : change -> string

(** Sessions, each once. Nobody: a person, or a program that runs by itself. *)
val by : change -> string list

(** Files are named from the root of the project, here and below. *)
val saved : t -> string -> change

val began : t -> now:float -> session:string -> call:string -> string list -> unit

(** It names its files now, if it could not before. A call that nobody has announced can have made whatever came since its session was answered last. *)
val ended : t -> session:string -> call:string -> string list -> unit

(** The turn is over, and calls that were refused have had no end. *)
val leaves : t -> session:string -> unit
