(** Which components the browser gets: those that a live page, an island or something else that is there anyway shows, themselves or through others.
    The rest is drawn on the server alone, so it may read there, and nothing of it is compiled for the browser. *)

(** Its name in the folder of an app, beside that of {!Facts}. *)
val file : string

(** The files of components that nothing in the browser says, one in a line. *)
val unseen : App_files.t -> Model.t -> string

(** Whether this file, by its path in the app, is one of them. *)
val is_unseen : string -> string -> bool

(** Those that are in one of the two texts and not in the other. *)
val changed : before:string -> now:string -> string list
