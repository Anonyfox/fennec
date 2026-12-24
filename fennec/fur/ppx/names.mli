(** Which values and modules a piece of code names, and for whom.

    A name that the code binds itself (a parameter, a [let], a case) is not among them: what is left are the names it
    takes from around it. {!Browser_copy} asks this to find out what the browser needs of a file and what only the
    server does.

    {[
      (* fun text -> Signer.sign key text *)
      let names = (Names.of_code)#expression e Names.nothing in
      Names.of_value names "key"      (* named *)
      Names.of_value names "text"     (* nobody: it is the parameter *)
    ]} *)

open Ppxlib

(** Where a thing is named, and whether it can only be this very thing: under [M.( … )] and after an [open M] a name may be
    [M]'s, so it is not [sure]. *)
type use = { place : location; sure : bool }

(** Who names a thing. *)
type users = { browser : use option; server : bool }

(** Of a name that does not occur. *)
val nobody : users

(** The names of a piece of code. *)
type t

(** None. *)
val nothing : t

(** The names of both. *)
val together : t -> t -> t

(** Everything in it is named by the server only. *)
val by_the_server : t -> t

(** What an [open] in front of it makes of names: each may be the opened module's. *)
val unsure : t -> t

(** Who names this value. *)
val of_value : t -> string -> users

(** What is named of a module: [path] is everybody who names it at all, [whole] who uses it as one thing (an argument of a
    functor, an [include], another name for it), [inside] what is named in it. *)
type through = { path : users; whole : users; inside : t }

(** Who names this module, [None] if nobody does. *)
val of_module : t -> string -> through option

(** The values and the modules that a piece of code gives a name. *)
type bound = { values : string list; modules : string list }

(** [(a, { b; _ })] binds [a] and [b]. *)
val bound_by_pattern : pattern -> bound

(** What the bindings of one [let] do. *)
val bound_by_bindings : value_binding list -> bound

(** What an item of a file does: a [let], a [module], an [external] … *)
val bound_by_item : structure_item -> bound

(** The names without those that are bound here. *)
val without : bound -> t -> t

(** Marks an expression as the server's: what it names counts as named by the server. *)
val servers : expression -> expression

(** Whether an expression is marked so. *)
val is_servers : expression -> bool

(** Collects the names of code: [(of_code)#expression e nothing]. *)
val of_code : t Ast_traverse.fold

(** The names of an item and of what follows it in its file, which has the names given. *)
val before : structure_item -> t -> t
