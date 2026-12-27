(** Programs that run beside each other, for a loop that waits for whatever comes first. ['a] says what each is for. *)

type 'a t

val create : most:int -> 'a t
(** So many at once. *)

val has_room : 'a t -> bool

val start : 'a t -> 'a -> folder:string -> ?env:string array -> ?output:string -> string list -> unit
(** Runs a program in a folder. What it prints goes into the file [output], or nowhere; what it says on stderr is kept. *)

val waiting : 'a t -> Unix.file_descr list
(** Something to read on one of these means that {!ended} has news. *)

type ending = { ok : bool; said : string }

val ended : 'a t -> ('a * ending) list
(** Those that have ended since the last time. It does not wait. *)

val stop : 'a t -> ('a -> bool) -> unit
(** Ends those that are for something that nobody wants any more. {!ended} does not tell of them. *)

val is_empty : 'a t -> bool
