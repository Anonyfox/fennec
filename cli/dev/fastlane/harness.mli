(** The harness ADAPTER and the shared "kit" adapters are built from.

    One coding harness (Claude Code, Codex, Mistral Vibe) is one {!t} value registered in
    {!Registry}; adding a harness is a new value, never a change to the core or to this kit. An
    adapter owns only the load-bearing deltas — where its hook config lives, the matcher/event for an
    edit, the extra steps it needs (a trust hash, an experimental flag), and the exact JSON shape it
    wants the feedback wrapped in. Everything mechanical lives here. *)

(** The outcome of installing/removing one harness's hook, for the human report. *)
type result = { harness : string; path : string; changed : bool; message : string }

(** A harness adapter.

    [install]/[uninstall] write or remove ONLY our marked hook, preserving the user's other settings;
    [render_feedback] wraps {!Journal.feedback_text} in this harness's injection JSON — the single
    per-harness output difference. *)
type t = {
  id : string;                                          (** stable key: ["claude"] | ["codex"] | ["vibe"] | … *)
  detect : unit -> bool;                                (** env sniff so [agent attach] self-registers *)
  installed : unit -> bool;                             (** harness present on this machine? gates auto-install (no config litter for unused harnesses) *)
  install : unit -> result;                             (** install ONE universal, project-agnostic entry *)
  uninstall : unit -> result;
  render_feedback : event:string -> text:string -> string;
  render_stop : (string -> string) option;  (** the turn-end (Stop) hook's "keep going: <reason>" output; [None] = no stop gate *)
}

(* ── the kit (used by adapters in this library) ── *)

(** The user's home directory ([$HOME]), the base of every harness config path. *)
val home : unit -> string

(** Read an environment variable ([None] when unset). *)
val getenv : string -> string option

(** The whole content of a file, or [None] when it is missing or unreadable. *)
val read_file : string -> string option

(** Write a file in full, creating its parent directories as needed. *)
val write_file : string -> string -> unit

(** JSON string escaper, shared with {!Journal}; doubles as a TOML basic-string escaper. *)
val json_escape : string -> string

(** Escape a string for a TOML basic (double-quoted) string. *)
val toml_basic_escape : string -> string

(** [contains haystack needle] is whether [needle] occurs in [haystack]. *)
val contains : string -> string -> bool

(** [find_sub haystack needle] is the index of the first occurrence of [needle], if any. *)
val find_sub : string -> string -> int option

(** The one constant marker baked as a trailing comment into our hook command, so install is
    idempotent, merge-safe, and uninstall precise. Constant because the entry is now universal (one
    per harness, project-agnostic). *)
val marker : string

(** The POST-tool hook command: re-exec the installing fennec binary as [fennec agent hook --harness
    <id>]. Project-agnostic — it finds the project of the edited file and stays silent unless a dev
    server is live there (see {!Hook.after}). No python guard, no baked root/dir. *)
val agent_command : harness_id:string -> string

(** The PRE-tool command: [fennec agent mark --quiet], by which the dev server knows whose a save is ({!Hook.before}). *)
val mark_command : unit -> string

(** The turn-end (Stop) hook command: [<fennec> agent stop --harness <id>] with the fastlane marker. *)
val stop_command : harness_id:string -> string

(** Idempotently install ONE (event, command) entry into a nested-JSON hooks file (Claude, Codex,
    Gemini share this), preserving every other key and hook. Adapters call it once per event — the
    pre-tool mark, then the post-tool hook — on the same file. [timeout] is the harness's hook timeout
    (Claude/Codex: seconds, default 15; Gemini: milliseconds, e.g. 15000). *)
val install_json_file : ?timeout:int -> harness_id:string -> path:string -> event:string -> ?matcher:string -> command:string -> unit -> result

(** Remove our marked entry from EVERY event array of a JSON hooks file, leaving the rest untouched.
    Also the removal path for Cursor's flat hooks.json (it just drops marked entries per event). *)
val uninstall_json_file : harness_id:string -> path:string -> result

(** Install our hook as an EXECUTABLE SCRIPT FILE that execs [command] (Cline's convention: one file
    per event in a hooks dir). Idempotent; refuses to clobber a file that isn't ours (no marker). *)
val install_script_file : harness_id:string -> path:string -> command:string -> result

(** Remove our marked hook script file (the inverse of {!install_script_file}); leaves a non-ours file. *)
val uninstall_script_file : harness_id:string -> path:string -> result

(** Install ONE entry into Cursor's flatter [{version:1, hooks:{<event>:[{command, matcher}]}}] file,
    append-safe. Remove with {!uninstall_json_file}. *)
val install_cursor_json : harness_id:string -> path:string -> event:string -> matcher:string -> command:string -> result

(** The camelCase injection shape Claude Code, Codex, and Gemini share:
    [hookSpecificOutput.additionalContext]. Empty text → [""] (no injection). *)
val render_camel : event:string -> text:string -> string

(** Cline's injection shape: [{"contextModification": text}]; empty text → ["{}"] (Cline's no-op). *)
val render_cline : event:string -> text:string -> string

(** Cursor's injection shape: flat [{"additional_context": text}] (snake_case); empty text → [""]. *)
val render_cursor : event:string -> text:string -> string

(** The whole path by which this program was called. The small one that opam installs stays, while the one that it has fetched makes room for the next version. *)
val absolute_exe : unit -> string
