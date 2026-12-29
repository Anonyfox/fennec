(** The files of an app: what [public/] has, the scripts and the stylesheets. *)

(** Whether the app is developed here. *)
val is_dev : bool

(** Those that a release has in it, by their names without a slash in front. The app's own [Routes] says it when the program is loaded. *)
val embed : (string -> string option) -> unit

(** What is at this path, such as ["/favicon.svg"]: from the folder that dune puts together while the app is developed, else from
    the program itself, also if a release is started with [FENNEC_ENV=development]. *)
val file : string -> string option

(** Serves them. While the app is developed a browser asks each time whether one has changed. *)
val paw : unit -> Paw.t
