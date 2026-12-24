(** Static linking of the stack's one non-system library (GMP, via zarith) into a release binary, so it
    runs on a box with only the OS. [prepare] vendors [libgmp.a] into a private dir under the release
    build root and writes a dune workspace whose [env] adds [-ccopt -L<dir>] to the release link (dune
    tracks link_flags, so it relinks). *)

(** Whether the release is linked with the static library. *)
type outcome =
  | Workspace of string  (** pass [--workspace <file>] to the release build *)
  | Skipped of string  (** why static linking stood down *)

(** Copies the archive and writes the workspace for the project at [root]. *)
val prepare : root:string -> outcome
