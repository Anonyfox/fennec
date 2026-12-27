(** The app's console as the bottom line of [fennec dev --console]. The console is a program of its own, which shares the data of the dev server; here is what is typed to it and what it
    answers, between the lines of everything else. *)

type t

val start : Ui.t -> root:string -> settings:(string * string) list -> Console_app.program -> t option
(** From now on the keys go to it. One that runs already on the same data is joined. [None] once it was said why there is none. The terminal is given back at the end ({!Ending}). *)

val fd : t -> Unix.file_descr
(** To wait on, beside the keyboard. *)

val turn : t -> [ `Open | `Closed ]
(** What was typed and what was answered since the last time. It never waits. Ctrl-C on its empty line ends [fennec dev]. *)

val is_old : t -> unit
(** The app has other code now, and the console keeps the one it was started with: that is said once. *)
