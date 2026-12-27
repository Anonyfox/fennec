(** One build by dune, beside everything else that goes on.

    {[
      let build = Dune_build.start ~root ~is_quiet:false [ "@examples/blog/dev" ] in
      …
      match Dune_build.ended build with
      | None -> ()  (* it builds *)
      | Some { is_good = true; _ } -> …
      | Some { said; _ } -> prerr_endline said
    ]}

    [fennec dev] compiles a save by itself, and dune builds the same afterwards, when nobody waits: so a plain [dune build] does, whose exit code says how it went. *)

type t

val start : root:string -> is_quiet:bool -> string list -> t
(** Of these targets, in the build folder and the profile of the dev loop ({!Build_dir}). [is_quiet]: whatever else wants the machine comes first. *)

val waiting : t -> Unix.file_descr option
(** To wait on: there is something to read, or it has ended. *)

type ended = { is_good : bool; said : string }

val ended : t -> ended option
(** Never waits. *)

val stop : t -> unit
(** Ask it to end, which it does in order: what is built stays built. {!ended} says when. *)

val pid : t -> int

val is_locked_out : ended -> bool
(** Another dune builds into that folder, so nothing is known of the files. *)

val distrust : root:string -> bool
(** A dune that was killed has not written down what it built, and would take files for current that are not. So dune's record is thrown away then, and all is built again.
    Whether that was so. *)
