(** Derive a dev-loop test's Dynlink chain from [dune describe workspace --format csexp].

    The warm test worker ({!Test_worker}) keeps the stable framework linked once and Dynlinks the rest per
    edit. This module computes that rest: every library in the test's closure the worker does not already
    carry (the closure of its preloaded libraries in the same graph), in dependency order — project
    libraries from the build dir, installed ones from their install dir — followed by the test module's
    [.cmo]. So any dependency an app adds stays on the warm path.

    Pure given the describe text and the inputs, hence unit-tested on a synthetic describe fixture. *)

(** A derived chain: load [cmas] first (dependency order, deps before dependents), then [cmo]. Project
    archives and [cmo] are workspace-relative (dune targets, resolved against the build root); installed
    archives are absolute. *)
type t = {
  cmas : string list;
  cmo : string;
}

(** Why a test cannot be warm-pathed (or why derivation failed). *)
type error =
  | Unknown_lib of string  (** a declared test dep is absent from the dune graph *)
  | No_archive of string   (** an installed lib the worker lacks has several archives, none named after it *)
  | No_describe            (** describe produced no libraries (build not ready / parse miss) *)

(** Human-readable rendering of an {!error}, for dev-log breadcrumbs. *)
val error_to_string : error -> string

(** [derive ~describe ~preloaded ~test_libs ~target] computes the chain, or an {!error}.

    - [build_prefix] : what the paths of the describe begin with, before the workspace-relative part
                       ({!Build_dir.describe_prefix})
    - [describe]    : what [dune describe workspace --format csexp] says
    - [preloaded]   : library names linked into the worker; their closure is provided, never reloaded
    - [test_libs]   : the test stanza's direct [(libraries …)] names (describe omits [(test)] stanzas,
                      so these come from the caller parsing the test's [dune])
    - [target]      : the test exe's workspace-relative target ([…/<name>.exe])
    - [files]       : the names in the folder of an installed library (default: those on the disk) *)
val derive :
  ?files:(string -> string list) ->
  build_prefix:string ->
  describe:string ->
  preloaded:string list ->
  test_libs:string list ->
  target:string ->
  unit ->
  (t, error) result

(** The full ordered object list the worker loads: [cmas] then [cmo]. *)
val objects : t -> string list

(** The byte [.cmo] of an [(inline_tests …)] runner, given its workspace-relative
    [inline-test-runner.exe] target. dune generates the runner main into a fixed pseudo-exe [t], so the
    object is [<dir>/.<lib>.inline-tests/.t.eobjs/byte/dune__exe__Main.cmo]. Loading it runs the tests the
    chain's library [.cma]s registered. *)
val inline_runner_cmo : runner_target:string -> string

(** [derive_inline … ~lib ~runner_target] — the warm chain for an [(inline_tests)] runner of [lib]:
    {!derive}'s closure seeded by [lib] itself (so [lib]'s own [.cma] is in the chain), capped with
    {!inline_runner_cmo} instead of an authored test module. *)
val derive_inline :
  build_prefix:string ->
  describe:string ->
  preloaded:string list ->
  lib:string ->
  runner_target:string ->
  unit ->
  (t, error) result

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
