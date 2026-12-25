(** Per-profile build directories — cargo's [target/{debug,release}] for dune. The ONE place that
    constructs [_build/…] build paths (the build-layout authority).

    The build ladder (see docs/internal/CLI-INTEROP.md § The build ladder for the full table):
    - [release] — prod/CI/install: native, optimized, tests stripped → [_build/release.noindex/default].
    - [dev] (default) — [dune build] / [dune runtest] / [fennec test]: native, tests present → [_build/default].
    - [fastdev] — [fennec dev] ONLY: bytecode, no -g, jsoo separate + no source-map → [_build/fastdev.noindex] (isolated).
    There is NO separate "test" profile: tests run under [dev]/[fastdev] and are stripped under [release].

    The dev loop ([fastdev], byte) and [dune build]/[fennec test] ([dev], native) used to share one
    [_build/default], so each invalidated the other and every switch forced a full rebuild. Giving
    [fastdev] its own build root (via dune's [DUNE_BUILD_DIR]) keeps both warm AND lets [fennec test]
    run while [fennec dev] is live (disjoint dirs ⇒ disjoint locks). All paths are computed from [root]
    (the absolute workspace root) + [FENNEC_DEV_PROFILE]. *)

(** The active build profile ([FENNEC_DEV_PROFILE], default ["dev"] — the standard [_build/default]).
    Only [fennec dev] sets it to ["fastdev"]; every other entry point sees the default. *)
val profile : unit -> string

(** The profile [fennec dev] runs under: ["fastdev"] normally, ["dev"] with [~debug:true]. The dev
    command exports this as [FENNEC_DEV_PROFILE]; the single home of the ["fastdev"] name. *)
val dev_loop_profile : debug:bool -> string

(** [dev_loop_build_command ~root targets] — the shell command that builds [targets] exactly as a default
    [fennec dev] will (its profile, its isolated build dir), so a harness about to spawn [fennec dev] can
    hand it a warm build. *)
val dev_loop_build_command : root:string -> string list -> string

(** [--profile <active profile>], for EVERY dune command the dev loop runs: a build dir is bound to one
    profile, and a command under another one (even [dune describe]) re-preprocesses the whole
    workspace and flips the dir — tens of seconds, twice. *)
val profile_flag : unit -> string list

(** [Some dir] to export as [DUNE_BUILD_DIR] for the active profile, or [None] to leave dune on its
    standard [_build] (the [dev]/[default] case, which then shares with [dune build]). *)
val dune_build_dir : root:string -> string option

(** The absolute build CONTEXT directory (where artifacts land) for the active profile — e.g.
    [<root>/_build/default] or [<root>/_build/fastdev.noindex/default]. *)
val context_dir : root:string -> string

(** The folder of the project whose code this file was built from, ["."] for the project itself. *)
val source_folder : root:string -> string -> string

(** The workspace that [dir] is in, as dune finds it: the outermost folder above it with a [dune-project] or a
    [dune-workspace]. Its [_build] is the one that is built into, also for a project inside of another. *)
val workspace_root : string -> string option

(** The workspace of the current directory, or what to say when there is none:
    {[ match Build_dir.here () with Ok root -> build root | Error why -> prerr_endline ("fennec clean: " ^ why) ]} *)
val here : unit -> (string, string) result

(** Where dune keeps what it has built in the active build root. *)
val dune_record : root:string -> string

(** The file that is there from the start of a [dune build --watch] until that dune has ended in order ({!Lifeline}). *)
val watching : root:string -> string

(** Run a dune that builds in this context once no other one builds in its folder, and say that it waits: for every fennec before this
    one, and for a dune started by hand for two minutes, after which it is dune that refuses. *)
val in_turn : context:string -> worked:('a -> bool) -> (unit -> 'a) -> 'a

(** Of all the fennecs that name this folder one runs at a time, and the others wait, after they have called [waiting]. *)
val alone : string -> waiting:(unit -> unit) -> (unit -> 'a) -> 'a

(** The profile [fennec release] builds under: ["release"] (native, optimized, inline tests stripped). *)
val release_profile : string

(** The absolute build root of a [fennec release] build: [<root>/_build/release.noindex] (its own, like
    cargo's [target/release]: sharing [_build/default] with [dev] flipped that dir's profile on every
    release, costing a full rebuild both ways). Deliberately env-INDEPENDENT (does {e not} read
    [FENNEC_DEV_PROFILE]) so it is right even inside a dev session carrying a fastdev [DUNE_BUILD_DIR]. *)
val release_build_dir : root:string -> string

(** The release build context: [<root>/_build/release.noindex/default] — where the artifact lands. *)
val release_context_dir : root:string -> string

(** Rename a release root an older fennec left as [_build/release] into place (nothing orphaned; the
    next build is a full one, once — dune keys its state on absolute paths). Call before a release build. *)
val prepare_release : root:string -> unit

(** [dune describe <args>] for {!Command}, answered in the form that {!Csexp} reads. It wants {!describe_env}. *)
val describe : string list -> string list

(** What {!describe} takes in the environment to run in a build dir of its own ([_build/describe.noindex]), so that it
    never waits on the lock the live [dune build --watch] holds. *)
val describe_env : root:string -> (string * string) list

(** The answer to {!describe}, asked in that folder once no other fennec asks there. *)
val ask : root:string -> string list -> Command.ended

(** What its paths begin with, before the workspace-relative part. *)
val describe_prefix : root:string -> string

(** Export [DUNE_BUILD_DIR] into this process's environment so every dune child (watch, worker build,
    describe) targets the per-profile root — first renaming an older fennec's plain-named root
    ([_build/fastdev]) into place. A no-op on the default ([dev]) profile.

    Isolated roots are named [<profile>.noindex]: the one directory exclusion Spotlight honours, so
    the dev loop's per-edit rewrites are not re-indexed (~0.65 CPU-s per rebuild, measured). *)
val export : root:string -> unit

(** Re-point a [_build/…]-relative path (the server exe a user passed, or discover found) at the active
    build root. Unchanged when off the default dir is not in effect, or the path isn't under [_build/]. *)
val retarget : root:string -> string -> string
