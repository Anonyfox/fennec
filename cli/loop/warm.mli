(** The answer to a save, long before dune has one: both sides of an app at once. *)

type t

val create : Side.places -> ask:(string list -> string) -> t
(** See {!Side.create} and {!Served.create}. It takes a second, and reads what dune has made: to be called when dune has built and rests. *)

val save : t -> string list -> [ `Begun | `Unknown ]
(** These files, by their paths in the project, have changed, are new or are gone. [`Unknown]: one of them is nothing that it can make something of, so
    dune has to answer, for this save and for those after it, until {!agrees}. *)

val program : t -> Program.t
(** What the app consists of, as dune has said when this began. *)

val server : t -> string list
(** What a server loads after the packages, in this order. It is there when an answer has nothing wrong. *)

val settled : t -> working_on:string list -> string list
(** Those among them that none of these modules, by their [.cmo] files, has an effect on: they can be loaded once for many servers. The server's own are not among them, for those
    start it. *)

(** Tests that are to run, and what they load after the packages. *)
type tests = {
  files : string list;
  only : string list;  (** the sources whose tests are meant. The others are there because these need them *)
  libraries : (string * string) list;  (** those that have some of them: the name, and the folder in the project *)
}

val tests : ?whole:bool -> t -> [ `All | `Concerned_by of string list ] -> tests option
(** The tests of all modules that use one of these, by their [.cmo] files as {!answer} has them, and of these themselves. [None]: there are none.
    With [`Concerned_by] only what they need is loaded, so a module that has to be there without being named is missing: a test that fails has to be asked
    again with everything there: [whole]. *)

val users : t -> string -> string list
(** The files of all modules that use the one in this file, however far away, by their paths in the project. *)

val needs : t -> string -> string list
(** The same the other way round. *)

val served : t -> Served.t
(** What browsers get. It is told of each module that is compiled, and answers apart: a server need not wait for it. *)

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

val is_working : t -> bool

val is_outgrown : t -> bool
(** Dune has built it, and what this began with is no longer so: how something is compiled, which packages there are, or which scripts. Only a new one ({!create}) goes on from there. *)

val is_behind : t -> bool
(** Whether it waits for dune, since a save that it does not know. *)

val agrees : t -> (string * bool) list
(** See {!Side.agrees}. What is under way is given up. *)
