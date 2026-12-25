(** The styles that stand in the files of components, each for the elements of its own file only.

    {[
      [%%style {css|
        .card { padding: 1rem }
        .card:hover { translate: 0 -2px }
      |css}]
    ]}

    The ppx gives the elements of the file the attribute [data-fur] with its {!scope}, and here every selector gets it too. *)

(** The styles in the source of a file, each with the offset where it begins. *)
val in_source : string -> (int * string) list

(** The scope of a file that has these styles. *)
val scope : string list -> string

(** A stylesheet for the elements of one scope. What stands in [@media] and its like is scoped, and [@keyframes] and its like have
    no selectors to scope. *)
val scoped : scope:string -> string -> string

(** The rules of a stylesheet that an e-mail can have in its [style=] attributes, as [(selector, declarations)]: those of one class,
    [.card], or one element, [p]. Programs for mail read no stylesheet. *)
val inline : string -> (string * string) list

(** Writes a module with [css], the styles of all [.mlx] below these folders, and [inline], for {!Fur_email.install}. The custom
    properties that the [:root] of the stylesheet [tokens] has are put in there, because programs for mail know no [var()].

    [check] gets each style as it is in its file, everything else blank: what it finds in a line is in that line of the file. *)
val write : ?check:(file:string -> string -> unit) -> ?tokens:string -> into:string -> string list -> unit
