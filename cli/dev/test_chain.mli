(** What the warm test worker ({!Test_worker}) loads to run the tests that stand in a library. It has the framework itself, and loads the rest
    with every edit: whatever else the library needs, in that order, the library, and the program that dune makes to run its tests. *)

type t = {
  cmas : string list;  (** archives, each after those it needs: a project's by its path in the workspace, an installed one by its whole path *)
  cmo : string;  (** the program *)
}

(** Why there is none, so that the tests run in a program of their own. *)
type error =
  | Unknown_lib of string  (** dune does not know it *)
  | No_archive of string  (** an installed library with several archives, none with its name *)
  | No_describe  (** dune said nothing *)

val error_to_string : error -> string

(** Pure, but for a look into the folders of installed libraries.
    @param files the names in such a folder (default: those on the disk)
    @param build_prefix what the paths in [describe] begin with ({!Build_dir.describe_prefix})
    @param describe what [dune describe workspace --format csexp] says
    @param preloaded the libraries that the worker has, with all that these need
    @param lib the library. Of several with this name, it is the one in the folder of [runner]
    @param runner its [inline-test-runner.exe], by its path in the workspace *)
val derive :
  ?files:(string -> string list) ->
  build_prefix:string ->
  describe:string ->
  preloaded:string list ->
  lib:string ->
  runner:string ->
  unit ->
  (t, error) result

(** All that the worker loads, in this order. *)
val objects : t -> string list

(** Parse the [library] entries out of what [dune describe workspace --format csexp] says. Exposed for callers that
    want the graph directly; [derive] is the usual entry point. *)
type lib = {
  name : string;              (** the public name when the library has one *)
  uid : string;
  local : bool;
  requires : string list;     (** dependency uids *)
  source_dir : string;        (** build-dir source dir (project) or install dir (installed) *)
  objs_name : string option;  (** dune's internal name — the archive's — from its [.<name>.objs] dir *)
}

(** Parse the output of [dune describe workspace] into its libraries, with their inline-test
    dependencies and source directories. *)
val libs_of_describe : string -> lib list
