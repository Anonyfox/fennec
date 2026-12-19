(** Structured view of a failed build's diagnostic text.

    The supervisor already captures dune's full diagnostic output per cycle (the [messages] field
    of a {!Dune_watch.event}); this turns the OCaml/dune format into placed problems so the UI can
    render a clean, persistent code-frame. It is a best-effort scanner: a format it doesn't
    recognise yields [[]], and the caller falls back to showing the raw text — so information is
    never dropped, only upgraded when recognised. *)

(** A diagnostic severity level as reported by the compiler or dune. *)
type severity = Error | Warning

(** A single compiler/linker problem parsed from dune's diagnostic output:
    file location, message text, the source excerpt, and any related hints. *)
type problem = {
  severity : severity;
  file : string;  (** path as dune reported it (workspace-relative) *)
  line : int;
  col : int;  (** 1-based start column; 0 if unknown *)
  message : string;  (** the Error:/Warning: text, flattened to one line *)
  excerpt : string list;  (** the source-frame lines dune printed, verbatim (often empty) *)
  related : string list;  (** secondary locations/hints for this SAME problem (folded in, not counted) *)
}

(** Parse captured diagnostic text into problems; [[]] if nothing recognisable was found. A
    secondary location with no Error/Warning of its own (e.g. a syntax error's "might be
    unmatched" hint) is folded into the preceding problem's [related], so the count stays honest.

    A problem in a generated client mirror (the [copy_files#] twin of an authored [web/…] file,
    under [client/…/<app>_client/…]) is dropped when the SAME error is reported for its authored
    source — the dev edits one file, so the panel shows one problem, not the source-plus-copy echo.
    A mirror problem with no authored twin (a genuinely client-only failure) is kept.

    A route file is a module of its app, so a page [web/apps/<app>/pack.mlx] shadows a library module
    [Pack] for the whole app — and the compiler reports it as "Unbound value Pack.price". An error in an
    app's file that names a module [M], where the app has a page [m.mlx] / [m.ml] or route folder [m/],
    gains a [related] hint naming that page. [exists] probes the filesystem (default [Sys.file_exists],
    paths as dune printed them). *)
val parse : ?exists:(string -> bool) -> string -> problem list

(** [(errors, warnings)] counts — one per primary problem. *)
val count : problem list -> int * int
