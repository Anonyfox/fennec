(** The lines of a file that another program writes to its end, each as soon as it is complete.

    It looks, every {!every}, and needs neither a process like [tail -f] nor the system's word for a change: in a container, where the
    files lie in layers, [tail] looks once a second, and an agent waited that long for each verdict. *)

type t

val with_file : string -> (t -> 'a) -> 'a
(** From the file's beginning. A file that starts anew, as a journal does with its server, is read from its beginning again.
    @raise Unix.Unix_error if it is not there *)

val lines : t -> string list
(** What is new, at once. *)

val wait : t -> float -> string list
(** What is new, as soon as there is something, and nothing after so many seconds. *)

val every : float
(** In seconds. *)
