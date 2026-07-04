(** Primitives shared by the codegen commands ([fennec new], [fennec add app]): name sanitization,
    template substitution, and file writing. Each scaffolder's own module stays about WHAT it emits. *)

(** Sanitize a user-supplied name into a valid OCaml library / package component: lowercase,
    non-alphanumeric runs collapsed to [_], a leading digit prefixed with [_]. ["my-cool-app"] becomes
    ["my_cool_app"], [""] becomes ["app"]. Pure. *)
val lib_name_of : string -> string

(** [subst ~find ~repl s] replaces every occurrence of [find] in [s] with [repl]. Plain substitution
    (not [Printf]), so template bodies may contain [%] and [{] freely. *)
val subst : find:string -> repl:string -> string -> string

(** Create [dir] and any missing parents (like [mkdir -p]); a no-op if it already exists. *)
val mkdir_p : string -> unit

(** Write [contents] to [path], creating parent directories as needed. Overwrites. *)
val write_file : string -> string -> unit
