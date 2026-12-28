(** The app that a command is for. An app is a folder whose [dune] includes {!App_dune.path}, and everything else follows from that. *)

type t = {
  root : string;  (** the folder of the project, absolute *)
  folder : string;  (** the app's in there, ["."] where it is the project itself *)
  home : string;  (** the same, absolute: it has the app's [test/] and its [dist/] *)
}

(** The app that this folder is in, by its own: both absolute. *)
val around : root:string -> string -> string option

(** From any folder of an app, that app. From one above, the app below it, if it is the only one. Otherwise the error says what to do. *)
val find : unit -> (t, string) result

(** Its server as bytecode, absolute. That is what the dev loop runs, since linking it takes no native compiler. *)
val server : t -> string

(** The alias of all that an app stands on, with nothing of the app itself. *)
val foundation : t -> string

(** The alias of all that a running app consists of: the server, and what pages bring along. *)
val dev : t -> string
