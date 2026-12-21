(** Run the one-shot production build: [dune build --profile release <target>].

    Under the [release] profile dune strips inline-test bodies (FENNEC_DROP_TESTS) and, for an app that
    has them, fires the [assets.ml] embed + web-root assembly rules (they are gated on
    [%{profile} = release]) — so building the native exe target pulls the whole deployable, assets and
    all, in a single invocation. dune's own output (progress, errors, the code frame) streams straight
    through to the user. *)

(** [run ?workspace ~root ~target ()] builds [target] (workspace-relative) from [root] in the release
    profile, in the release build root [_build/release.noindex] regardless of any inherited [DUNE_BUILD_DIR]
    (a live [fennec dev] exports a fastdev one) — so it never flips the dev build dir, and the artifact
    lands where {!Target} expects it. [workspace] is an extra dune workspace file ({!Static_link}'s
    static-GMP link flags). [Error msg] if dune exits non-zero (dune has already printed why). *)
val run : ?workspace:string -> root:string -> target:string -> unit -> (unit, string) result
