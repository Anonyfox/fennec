(** What an open page is told of a save, when it can take it over without being loaded again: see [Fennec_host.Livereload_page]. *)

val fits : read:(string -> string) -> saved:string list -> Fennec_loop.Served.answer list -> bool
(** Whether the next server says the same to a page that takes over what these answers have. That is so when all that was saved is what a page draws. *)

val patch : from:string -> into:string -> styles:string option -> Fennec_loop.Served.answer -> string
(** For the pages that show [from]. [styles] are those of the components, when they are others now. *)

val styles : string -> string option
(** The stylesheet in the text of the app's [styles.ml]. *)
