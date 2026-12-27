(** A release with nothing beside it: on Linux all is linked in, the C library too; on macOS all but what is the system's. *)

type outcome =
  | Workspace of string  (** for [dune build --workspace] *)
  | Skipped of string  (** why it is linked as dune does it by itself *)

val prepare : root:string -> outcome
(** Writes the workspace for the project at [root] into the release's build folder. *)
