(** The files of [texts/], a language each, and what the program and the pages get of them. *)

type file = { lang : string; path : string; plural : Plural.t; po : Po.t }
type t = { written_in : string;  (** the language of the code *) files : file list }

val read : string -> (t, string) result
(** The folder, or what is wrong in it: file, line and why. A translation has the {names} of its text, no other ones. *)

val is_a_language : string -> bool
val langs : t -> string list
(** The one of the code first. *)

val missing : file -> Said.t list -> Said.t list
(** What nobody has translated, each once. *)

val for_ : file -> Said.t list -> Said.t list
(** What belongs into it: all, or in the language of the code only what Fennec says, which is English. *)

val once : Said.t list -> Said.t list

val line_of : file -> Said.t -> int
(** Where it stands in the file, once that is written. *)

val merged : ?names:string list -> file -> Said.t list -> file
(** With an entry for each name of a page whose address says the language, with an entry for each text that is said, in their order, and with where. What is said no more stays at the end, if it was translated. *)

val new_file : folder:string -> written_in:string -> string -> file

(** {1 What is made of them} *)

val to_ocaml : t -> string
(** For the server: all of them. *)

val to_js : file -> script:string option -> string
(** For a page: those whose text is in this script of the app, or all. The addresses are for a script that knows pages with a language. *)
