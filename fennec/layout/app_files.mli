(** The files of an app, by their paths in it: on disk, or as somebody has them in memory. *)

type t = {
  entries : string -> string list;  (** what is in a folder, in order. Of one that is not there, nothing *)
  is_folder : string -> bool;
  read : string -> string option;
  says : string -> Says.page;  (** of its text, or of an empty one. Who has the files in memory can remember it *)
  names : string -> string list;  (** the modules that its text says, {!Says.names} *)
}

val on_disk : string -> t
val is_there : t -> string -> bool

(** The text of a file, empty if it is not there. *)
val text : t -> string -> string

(** All files below a folder. What has a dot in its name is no folder of modules. *)
val files : t -> string -> string list
