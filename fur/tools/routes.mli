(** The pages of an app are its files, and so are their paths.

    - [about.mlx] is [/about], [docs/index.mlx] is [/docs]
    - [products/id_.mlx] is [/products/:id]
    - [docs/rest__.mlx] is [/docs/*], everything below that no other page takes
    - [rest__.mlx] of the app itself is its page for what is not there, with a 404
    - [layout.mlx] stands around all of them, and [main.mlx] says where the app is and what document it has

    Each is a module with a [make], in a library with [(include_subdirs qualified)]. *)

type segment = Literal of string | Param of string | Rest of string

(** The segments of a page, of its file in the app: ["products/id_.mlx"]. [None] for the layout, for main, and for what is no
    page. *)
val segments : string -> segment list option

(** ["/products/:id"], as {!Fur.Router.page} takes it. *)
val pattern : segment list -> string

(** What the page is called in the [Paths] of its app: [products_id]. *)
val name : segment list -> string

(** Whether this is the page for what is not there. *)
val is_missing : segment list -> bool

type page = { file : string; segments : segment list }

(** The pages of the app in this folder as they are to be asked: a name before a parameter, and that before a rest.
    @raise Failure for two pages of one path, and for a rest that something follows. *)
val pages : string -> page list

(** Whether the app is without a bundle of its own, with [let static = true] in its [main.mlx]. *)
val is_static : string -> bool

(** Writes [routes.ml], the router and the mount of the app, and [paths.ml], a function for each path:
    [Paths.products_id ~id]. *)
val write : app:string -> into:string -> unit
