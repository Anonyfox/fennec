(** The answer to a save, long before dune has one: both sides of an app at once. *)

type t

val create : Side.places -> ask:(string list -> string) -> t
(** See {!Side.create}. It takes a second, and reads what dune has made: to be called when dune has built and rests. *)

val save : t -> string list -> [ `Begun | `Unknown ]
(** These files, by their paths in the project, have changed, are new or are gone. [`Unknown]: one of them is nothing that it can make something of, so
    dune has to answer, for this save and for those after it, until {!agrees}. *)

val waiting : t -> Unix.file_descr list

(** What a save, or several that came one after another, comes to. *)
type answer = {
  wrong : Side.wrong list;  (** of the server's side first. What both say is there once *)
  server : string list;  (** the modules that are new, by their [.cmo] files *)
  browser : string list;
  ms : float;  (** since the first save that has no answer yet *)
}

val step : t -> answer option
(** To be called whenever {!waiting} has something to read. It never waits. The answer comes once, when nothing is left to do, and is about the files
    as they were saved last. *)

val is_working : t -> bool

val is_behind : t -> bool
(** Whether it waits for dune, since a save that it does not know. *)

val agrees : t -> (string * bool) list
(** See {!Side.agrees}. What is under way is given up. *)
