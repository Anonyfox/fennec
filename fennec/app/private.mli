(** The files of [private/]: articles, prompts, price lists, whatever the server reads and nobody can ask for by its address. They are in the
    program, in development as in a release, so they are there wherever it runs, and a change of one is a change of the code: what tests it runs again.

    {[
      let system_prompt = Fennec.Private.file "prompts/support.md"
      let articles = Fennec.Private.folder "articles"
      let find slug = List.assoc_opt (slug ^ ".md") articles
    ]} *)

val file : string -> string
(** Read a file on the server, one of [private/]: a prompt, a price list, a CSV. Named at the top of a file, one that is not there stops the start
    and each test, and never a visitor.
    @raise Invalid_argument if there is none of this name *)

val folder : string -> (string * string) list
(** The files of a folder in [private/] with their texts: Markdown articles, pages, prompts. Each by its path below the folder, in the order of the names. A name that a visitor gives is looked up in
    this list, so it never leads out of the folder. [folder ""] has all of [private/].
    @raise Invalid_argument if there is none of this name *)

(**/**)

val embed : (string * string) list -> unit
