(** Which packages an app stands on, as opam reads it: for a machine that has none of them yet. *)

val write : root:string -> into:string -> (unit, string) result
(** The [.opam] files of the project, into a folder of their own. An app says its packages in [dune-project] alone, and then dune writes them there. *)
