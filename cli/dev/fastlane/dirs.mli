(** Where the fastlane reads and writes: the user's home (harness configs) and state dir (the stable
    hook binary, verdict journals). The one authority — so a test can redirect all of it at once. *)

(** [$HOME] (an empty value reads as unset; ["."] if absent), unless overridden by {!with_home}. *)
val home : unit -> string

(** [$XDG_STATE_HOME], else [<home>/.local/state]; under {!with_home}, always [<dir>/.local/state]. *)
val state : unit -> string

(** [with_home dir f] runs [f] with {!home} = [dir] (and {!state} beneath it), restoring afterwards
    even if [f] raises. Process-local: the real environment is never touched. *)
val with_home : string -> (unit -> 'a) -> 'a

(** Delete a directory tree in-process (symlinks removed, never followed; a missing path is fine). *)
val remove_tree : string -> unit

(** The folder of the project that this one is in: the outermost with a [dune-project] or a [dune-workspace], for dune takes that one. *)
val workspace_root : string -> string option
