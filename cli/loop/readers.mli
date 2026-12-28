(** Who has to be compiled again when an interface has become another one.

    A module that is compiled reads the interfaces of those that it names, and of those that these speak of. When none of them means anything else than before, what the compiler makes of it is the
    same as before, but for one thing: at the end of a compiled file stand the digests of all interfaces that it goes back to. Those can be written in. In a large app that is nearly everybody. *)

(** What the compiler that stands by tells of a module that it has made. *)
type about = {
  face : string;  (** its interface, and the same text again for one that means the same *)
  takes : string list;  (** modules of which it has definitions as its own, or ["*"] *)
  shows : string list;  (** what its interface speaks of, as paths: [Item.t] *)
}

val of_text : string -> about list
(** Of several, one after another. One of which nothing can be told means something else each time, and shows everything. *)

val unknown : string -> about
(** One of which that is known only: its text as it is. *)

val who : Modules.t -> about:(Modules.id -> about) -> users:Modules.id list -> means_another:bool -> ?others:string list -> Modules.id -> Modules.id list
(** Of its [users], who all go back to it, those that have to be compiled again now that it is another one. When it is the module of a folder, [others] are the names in it that have come, gone or mean another module. *)
