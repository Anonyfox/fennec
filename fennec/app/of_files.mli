(** The apps of a program, put together from the files in [web/apps/].

    Each file says what it is when the program is loaded, as a component says what it does: the ppx writes that line. [Routes] says only where each of them is, by
    their names. So it is compiled without any of them, and again only when a file comes or goes. *)

(** What a file is, with who may open it. *)
type file =
  | Shows of Who.t * Fur.Router.page  (** a page that its app draws, its page for what is not there, or a layout further in *)
  | Serves of Who.t * (Fennec_web.Handler.around -> Paw.t)  (** one that answers by itself, with what stands around it *)
  | Answers of Who.t * Web_app.answer list  (** for machines *)
  | Frames of Who.t * Fur.Router.page * (unit -> string option)  (** the layout of an app, with its language *)
  | Explains of (status:int -> why:string -> Fur.Router.page)  (** [error.mlx] *)

val here : string -> file -> unit
(** By its path in [web/apps/], without its ending: [here "shop/products/id_" (Shows (guard, make))]. *)

(** How a page stands in its app. *)
type stands =
  | Below of string * string  (** a layout around it, by the beginning of the pattern that it is for and its file; the outermost first *)
  | Asked of string  (** the deepest of these of which the server says who may see it *)
  | Apart  (** a link to it asks the server, which says who may open it *)

val app :
  ?document:(Fur.Doc.ctx -> Fur.vnode) ->
  ?static:bool ->
  ?langs:bool ->
  ?to_its_language:bool ->
  ?login:string ->
  ?styles:string ->
  ?live:bool ->
  ?files:string list ->
  base:string ->
  string ->
  (string * string * stands list) list ->
  Web_app.t
(** An app by its name, with the pattern below [base] and the file of each page, in the order in which they are asked.
    @param document around all of its pages. An app without one draws nothing, and is for machines
    @param langs whether there are several languages, so that a link into another one loads the page
    @param to_its_language whether its beginning leads to the one of the visitor
    @raise Invalid_argument for a file that has not said what it is *)
