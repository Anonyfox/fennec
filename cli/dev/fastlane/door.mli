(** Where a hook asks [fennec dev], and hears what the {!Desk} answers: a socket, a line of JSON on it, and the answer until its end. *)

type t
type visitor

val open_ : string -> t
(** At this path. @raise Unix.Unix_error if it cannot *)

val waiting : t -> Unix.file_descr list
(** One of them can be read when there is something for {!requests} or {!is_gone}. *)

val requests : t -> (Desk.request * visitor) list
(** What has come, in its order. Never waits. *)

val is_gone : t -> visitor -> bool
val answer : t -> visitor -> string -> unit

(** {1 The hook's side} *)

type answer = Said of string | Too_late | Nobody

val ask : string -> timeout:float -> Desk.request -> answer
(** [Began] is told and not answered: [Said ""]. *)
