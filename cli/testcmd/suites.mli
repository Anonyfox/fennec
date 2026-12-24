(** Discover and build the suite executables for a cut by directory convention
    ([test/http/*.ml], [test/browser/*.ml]). Path logic is pure; readdir and dune-build are I/O. *)

(** A discovered suite: its name, root-relative dune build target, and absolute artifact path. *)
type t = {
  name : string;    (** suite name (source basename without [.ml]) *)
  target : string;  (** dune build target, ROOT-relative (built after chdir to the root) *)
  exe : string;     (** absolute path to the built artifact *)
}

(** The app's folder relative to the workspace [root] ("" when they are the same). Pure. *)
val relativize : root:string -> string -> string

(** The built artifact path: [<root>/_build/default/<reldir>/<dir>/<name>.exe]. Pure. *)
val exe_path : root:string -> reldir:string -> dir:string -> name:string -> string

(** The dune build target, root-relative: [<reldir>/<dir>/<name>.exe]. Pure. *)
val build_target : reldir:string -> dir:string -> name:string -> string

(** Discover the suites in [<app>/<dir>], sorted (deterministic); [] if the directory is absent. *)
val discover : root:string -> app:string -> dir:string -> t list

(** Build the suite artifacts in one [dune build]; dune's own errors surface to the user. *)
val build : t list -> (unit, string) result
