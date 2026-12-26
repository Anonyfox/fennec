(** Where dune puts an app. The server and the pages are built apart, since one text is compiled for each of them: [default/] has
    what runs on the server, [browser/] beside it what the server gives out. The server in development and the [fennec] command both ask here. *)

(** The folder [name] with the files that this server gives out. *)
val web_root : name:string -> string -> string
