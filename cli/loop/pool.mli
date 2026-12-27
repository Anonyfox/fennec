(** Programs that run beside each other, for a loop that waits for whatever comes first. ['a] says what each is for. *)

type 'a t

val create : ?standing:Standing.t -> most:int -> unit -> 'a t
(** So many at once. What one of the {!Standing} ones can do is not started. *)

val has_room : 'a t -> bool

val start : 'a t -> 'a -> folder:string -> ?settings:(string * string) list -> ?output:string -> ?begun:Spawn.t -> string list -> unit
(** Runs a program in a folder, a whole path. What it prints goes into the file [output], or nowhere; what it says on stderr is kept. [settings] are added to the environment.
    [begun] is one that does the same and runs already; if it fails, this one is run, and says why. *)

val waiting : 'a t -> Unix.file_descr list
(** Something to read on one of these means that {!ended} has news. *)

type ending = { ok : bool; said : string }

val ended : 'a t -> ('a * ending) list
(** Those that have ended since the last time. It does not wait. *)

val stop : 'a t -> ('a -> bool) -> unit
(** Ends those that are for something that nobody wants any more. {!ended} does not tell of them, and they write nothing afterwards. *)

val is_empty : 'a t -> bool

val ask : 'a t -> folder:string -> string list -> unit -> string option
(** Asks a program that stands by, beside all that runs, and gives a way to wait for what it says. [None] when it does not stand by, or says nothing. *)

val begin_ : 'a t -> folder:string -> string -> unit
(** This program will be started, so it can stand by from now on, if it is one of those that can. *)

val close : 'a t -> unit
(** Ends all, those that stand by too. *)
