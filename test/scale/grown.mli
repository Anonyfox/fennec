(** An app of any size, made up: so many areas of a business, spread over so many apps.

    An area is twelve modules, as many of each kind as the large apps have that Fennec is for: a collection, four workflows of sixty
    lines, three components within each other, a publication, a method, a page and a page with a form. The workflows of an area call each
    other, and twenty areas call the one before them. *)

val files : areas:int -> apps:int -> (string * string) list
(** Each with its path in the project. *)

val folder : int -> string
(** Where the files of an area are, below [collections], [workflows] and the parts of [web]. *)

val app : apps:int -> int -> string
(** The app that shows an area. *)

val page : apps:int -> int -> string
(** The address of its page, and of its form with ["/new"] behind it. *)
