(** Where the last [fennec dev] left off, so that the next one need not ask dune first.

    When dune has built the files as they are and all agrees, what lies in its folder is what they come to, and stays so until something changes. So that is written
    down: the files, how each one looked, and what dune said of its rules. Whoever starts later finds what has changed since, which is what was saved while nobody looked, and goes on from
    there as after any save. Dune looks at it all afterwards, when nobody waits.

    Nothing is believed that could be otherwise: another program, compiler, package or environment, another build in that folder, a file that says how something is built, one that has come or
    gone. Then there is nothing to go on from, and dune is asked. *)

type look = float * int * int
(** Of a file, as {!Fennec_watch.Watch.files} has it. *)

type t = {
  files : (string * look) list;  (** of the project, as dune has built them *)
  foundation : string list;  (** the compiler, the packages and whatever else is not the project's, by their whole paths *)
  rules : string;  (** what [dune rules] said *)
}

val keep : root:string -> folder:string -> t -> unit
(** For the app in this folder of the project. Dune has built all of it without an error, and rests. *)

val find : root:string -> folder:string -> files:(string * look) list -> (string * string list) option
(** The rules, and which files are other ones now than dune has built. [None]: dune has to be asked. *)
