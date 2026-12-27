(** Runs of an app without a program for them: a parent has the framework and the packages loaded, and has the
    app's own modules linked, and makes a copy of itself for each, which runs them. That is so for a server and for some tests alike.

    {[
      let parent = Result.get_ok (Forks.start ~ocamlc ~folder:"_build/loop.noindex/parent" ~stubs ~settings:[] archives) in
      let server = Forks.fork parent ~folder:"." ~settings:[ ("FENNEC_PORT", "4000") ] [ "app.cma"; "server.cmo" ] in
      while Forks.status server = None do
        ignore (Unix.select (Forks.waiting parent) [] [] 1.);
        Forks.step parent;
        print_string (Forks.said server)
      done
    ]}

    Nothing here waits. *)

type t

val start : ocamlc:string -> folder:string -> stubs:string list -> settings:(string * string) list -> string list -> (t, string) result
(** Compiles the parent, once for a compiler, into [folder], starts it, and has it load these archives. What is forked before that is done comes after it.
    [stubs] are the folders of their libraries in C, [settings] its environment beside this process's own. *)

val again : t -> ocamlc:string -> folder:string -> stubs:string list -> settings:(string * string) list -> string list -> (unit, string) result
(** From the beginning, with other archives, but at the same places and with the forks that run: whoever comes meanwhile is answered by these, and waits when there is none.
    Not for one that is {!Broken}. *)

val compile : ocamlc:string -> folder:string -> ?of_:string -> into:string -> (string * string) list -> string list -> (string, string) result
(** The files with these names and texts, in this order, with these options, made into a file of that name somewhere in [folder]; its path, or what the
    compiler says. It is made once, for this compiler and whatever [of_] says else. *)

type state = Loading | Ready | Broken of string  (** it cannot load what it was given, or is gone *)

val state : t -> state
val waiting : t -> Unix.file_descr list

val step : t -> unit
(** To be called when {!waiting} has something to read, and now and then: it also ends what does not listen to {!stop}. *)

val changed : t -> string list -> unit
(** These files are not what they were when a {!fork} had them, or are gone. Each is linked once, and never looked at again before this is said. *)

val listen : t -> keep:int list -> Unix.file_descr list -> unit
(** At the places of these sockets, and at those that it has with the ports [keep], and no others, for the servers that are forked from then on: they are not opened anew by each, so whoever comes between two of
    them waits. These here may be closed afterwards. *)

val tell_visitors : t -> string option -> unit
(** Whoever comes to one of these places gets this, once he has said what he wants, and does not wait for the next server. To be taken back before that one begins. *)

type fork

val fork : t -> ?after:fork list -> folder:string -> settings:(string * string) list -> string list -> fork
(** The modules of these files are run in their order, the last one when those before it, [after], have ended. *)

val pid : fork -> int option
(** Once it has begun. *)

val said : fork -> string
(** What it has written since this was asked last. *)

val status : fork -> Unix.process_status option
(** Once it has ended, and all it wrote is here. *)

val does_not_fit : Unix.process_status -> bool
(** Its files are of different builds, or one is missing: none was run, and nothing in the app has failed. *)

val stop : fork -> unit
(** Asks it to end, and ends it when it has not after a moment. *)

val close : t -> unit
(** With all forks. *)
