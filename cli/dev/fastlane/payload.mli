(** What a harness tells its hook about the tool that runs. *)

type t

val read : string -> t
(** The JSON on the hook's standard input. What is none has no field. *)

val string : t -> string -> string option
(** The first text of that name, the current level before deeper ones: every harness nests it elsewhere. Never one inside of another text, as in the file that is written. *)

val root : t -> string
(** Of the project that it is about: that of the edited file, else that of the session. As [fennec dev] has it, without links. *)

val tool : t -> string option

val tool_kind : t -> [ `Edit | `Shell | `Other ]
(** [`Other] reads. *)

val session : t -> string
(** {!Desk.anonymous} if the harness tells none. *)

val call : t -> string
(** The same before the call and after it, [""] if the harness tells none. *)

val files : root:string -> t -> string list
(** What an edit names, from the root of the project. None for a shell. *)
