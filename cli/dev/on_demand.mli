(** A [fennec dev] that an agent's hook has started, because there was none when the agent edited an app. It is detached, writes what it says into the folder of the {!Journal}, and
    ends when nobody has needed it for an hour. Whoever types [fennec dev] takes over from it.

    One that a person has ended stays ended until somebody types [fennec dev] again, and so does one that could not start. *)

(** {1 The hook's side} *)

val start : root:string -> files:string list -> string
(** For the app of these files, if there is one and nobody wants it to stay ended. What the agent is told about it, [""] if nothing was started. *)

(** {1 The dev server's side} *)

val is_only_one : root:string -> bool
(** It is now the one of this project, until the process ends. [false]: another one is. *)

val takes_over : root:string -> unit
(** The same for one that somebody has typed: the others have been told to end. *)

val goes_on : unit -> unit
(** The process is about to become another program, which is the one of this project then: in between nobody finds that there is none. *)

val stays_ended : root:string -> unit
(** A person has ended it. *)

val leaves_word : root:string -> unit
(** From here on an end that is not {!Ending.now}'s is told to the agent by the next hook, and nothing is started again. *)

val is_over : last:float -> now:float -> bool
(** Nobody has needed it since [last]. *)
