(** The answer to a save, long before dune has one: both sides of an app at once. *)

type t

val create : Side.places -> ?known:string -> ?build:(string list -> unit) -> ask:(string list -> string) -> unit -> t
(** See {!Side.create} and {!Served.create}. It takes a second, and reads what dune has made: to be called when dune has built and rests.
    [known] are the {!rules} of an earlier time, when nothing that says how the app is built has changed since.

    With [build], what dune has made of the app itself does not count, and may not be there: only what [@foundation] names is as it has to be. All is compiled here: {!step} answers as after a save of every file.
    [build] has dune make those of these archives that are its own. *)

val save : t -> string list -> [ `Begun | `Unknown ]
(** These files, by their paths in the project, have changed, are new or are gone. [`Unknown]: one of them is nothing that it can make something of, so
    dune has to answer, for this save and for those after it, until {!agrees}. *)

val program : t -> Program.t
(** What the app consists of, as dune has said when this began. *)

val program_by : Side.places -> string -> Program.t
(** The same by the {!rules} alone.
    @raise Failure when they are not those of an app *)

val rules : t -> string
(** All that dune has said. *)

val says_how : string -> bool
(** Whether it says in this file how something is built, by its name. *)

val server : t -> string list
(** What a server loads after the packages, in this order. It is there when an answer has nothing wrong. *)

(** Tests that are to run, and what has to be there for them after the packages: all but the server. *)
type tests = {
  files : string list;
  only : string list;  (** the sources whose tests are meant *)
  libraries : (string * string) list;  (** those that have some of them: the name, and the folder in the project *)
}

val tests : t -> [ `All | `Concerned_by of string list ] -> tests option
(** The tests of all modules that use one of these, by their [.cmo] files as {!answer} has them, and of these themselves. [None]: there are none. *)

val users : t -> string -> string list
(** The files of all modules that use the one in this file, however far away, by their paths in the project. *)

val needs : t -> string -> string list
(** The same the other way round. *)

val served : t -> Served.t
(** What browsers get. It is told of each module that is compiled, and answers apart: a server need not wait for it. *)

val close : t -> unit
(** Whoever has made one ends what it has started. *)

val waiting : t -> Unix.file_descr list
(** Of the compiler. {!Served.waiting} is beside it. *)

(** What a save, or several that came one after another, comes to. *)
type answer = {
  wrong : Side.wrong list;  (** of the server's side first. What both say is there once *)
  warned : Side.wrong list;  (** what the compiler says of modules that it accepts *)
  server : string list;  (** the modules that are new, by their [.cmo] files *)
  browser : string list;
  ms : float;  (** since the first save that has no answer yet *)
}

val step : t -> answer option
(** To be called whenever {!waiting} has something to read. It never waits. The answer comes once, when nothing is left to do, and is about the files
    as they were saved last. *)

val steps : t -> int * int
(** How many modules are compiled, of all, on both sides. *)

val is_working : t -> bool

val is_outgrown : t -> bool
(** Dune has built it, and what this began with is no longer so: how something is compiled, which packages there are, or which scripts. Only a new one ({!create}) goes on from there. *)

val is_behind : t -> bool
(** Whether it waits for dune, since a save that it does not know. *)

val agrees : t -> (string * Side.verdict) list
(** See {!Side.agrees}. What is under way is given up. *)
