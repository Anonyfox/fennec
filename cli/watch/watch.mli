(** Which files of a project have changed.

    {[
      let watch = Watch.start ~root:"/home/me/shop" ~is_ours:(fun name -> name.[0] <> '_') in
      ignore (Unix.select [ Watch.ready watch ] [] [] 1.);
      List.iter print_endline (Watch.changed watch)   (* web/components/card.mlx *)
    ]} *)

type t

val start : root:string -> is_ours:(string -> bool) -> t
(** Everything below [root], but no file and no folder whose name [is_ours] refuses. Links are not followed. *)

val ready : t -> Unix.file_descr
(** To wait on: there is something to read when a file has changed. *)

val changed : t -> string list
(** The files that were written, made, moved or deleted since it was asked last, by their paths in [root], each once. It never waits. A save
    that is over before this is called is among them. *)

val files : t -> (string * (float * int * int)) list
(** All that are there, as {!changed} saw them last: when each was written, its number and its size. *)

val stop : t -> unit
