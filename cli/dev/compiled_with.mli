(** What dune has built an app with: the program, the compiler and the packages.

    When one of these is another one, dune compiles all of the app again, or links all of it, a process for each step. [fennec] compiles all of it in less time, as for an app that is new here
    ({!First_start}). So it is written down what they were. *)

val keep : root:string -> folder:string -> string list -> unit
(** For the app in this folder of the project, when dune has ended: {!Left_off.t}'s foundation. *)

val is_another : root:string -> folder:string -> bool
(** By what is in them: one that has only been installed again is the same. [false] when nothing is known. *)
