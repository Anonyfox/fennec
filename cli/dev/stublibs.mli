(** Put the dirs holding the project's C-stub dlls — and the opam switch's stublibs — on
    [CAML_LD_LIBRARY_PATH], so a directly-spawned bytecode server can [dlopen] them (e.g. the mongo
    driver's libmongoc stub) without [dune exec] / [opam env]. *)

(** [ensure ()] augments [CAML_LD_LIBRARY_PATH] (idempotently; mutates this process's env, which
    spawned children inherit). Call it AFTER the build / at spawn time: the project's per-lib
    [dll*.so] dirs (under the active profile's build context, {!Build_dir.context_dir}) are found by
    a directory walk, so they must already exist. Relies on the per-lib build dirs, not the
    install-staging dir (which only a full / [@install] build populates), so a targeted
    [fennec test] / [fennec dev] build is enough. The walk runs once; later calls are free.
    @param context another build context to look in, for a program that dune runs inside one *)
val ensure : ?context:string -> unit -> unit

(** Make the next {!ensure} walk again — after a build that may have made a new stub library: the first one,
    which has whatever changed while nothing watched, and one that a [dune] file began. *)
val invalidate : unit -> unit
