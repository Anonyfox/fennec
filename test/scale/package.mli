(** A package from elsewhere that the app stands on, which is another one now and then, as after [opam upgrade]. *)

type t

val start : folder:string -> t
(** It is installed below this folder, and found from now on by whatever is started. *)

val update : t -> unit
(** What it says is another number. Every second time what it means is something else too, so whatever is compiled with it has to be compiled again. *)

val files : below:string -> (string * string) list
(** What an app has to have to use it: a page that shows the number, as the server and as the browser have it. *)

val page : string
val number : t -> int
