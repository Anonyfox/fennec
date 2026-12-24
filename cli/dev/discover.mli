(** Find THE server in a dune project — the single executable that calls [Fennec.serve] — with no
    config and no folder conventions. See [discover.ml] for the rationale. *)

(** Everything the supervisor needs for a discovered server: workspace root, source dir,
    built executable path, and the dune targets to build and watch. *)
type t = {
  root : string; (** dune workspace root (absolute) *)
  name : string; (** the server executable's name *)
  src_dir : string; (** its source directory, workspace-relative *)
  home : string; (** the app's folder, absolute, which has its test/ and its dist/: the current directory, or the next
                     one above it that has a server in it or below *)
  exe : string; (** the built bytecode, absolute: …/_build/default/<src_dir>/<name>.bc *)
  targets : string list; (** the dune target(s) to build and watch for it *)
  workspace : Csexp.t; (** all that {!describe} says *)
}

(** Discover the single server executable in the cwd subtree or, where there is none, in that of the next
    folder above it with one: from any folder of an app, the app's. Else a clean, actionable error message
    (zero found → how to point at it explicitly; more than one → which, and how to disambiguate). *)
val find : unit -> (t, string) result

(** What dune says of the workspace: its executables and libraries, their modules and folders, what they
    need. Or why it does not. *)
val describe : unit -> (Csexp.t, string) result

(** Does this OCaml source START a server (call [Fennec.serve])? A discovery heuristic: comments and
    string literals are stripped first, so a mention of "serve" in prose is not a call, and "serve"
    matches only as a whole identifier (not "preserve"). Pure; unit-tested. The runtime is the real
    guarantee — {!Fennec.serve} refuses a second call regardless. *)
val calls_serve : string -> bool

(** Enabled inline test libraries as (source directory, library name), including
    unbuilt runners. None when this Dune cannot describe tests. *)
val inline_tests : root:string -> (string * string) list option

(** What {!inline_tests} runs, for a caller that does so in the background. {!inline_tests_of} reads the answer. *)
val describe_tests : root:string -> string list

(** The libraries in the answer to {!describe_tests}. *)
val inline_tests_of : Command.ended -> (string * string) list option
