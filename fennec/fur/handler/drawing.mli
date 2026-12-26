(** For whom something is drawn, while it is drawn. A component runs on the server for the first page and then in the browser, and there it has the documents that
    this visitor has subscribed to, and no database. So that both draw the same, and nobody's page has what no publication has let them see, the server gives a
    component no more than that. What the server draws for good, a page of a static app or one with a [load], is its own code and reads what it likes.

    Whatever draws says [during]; whoever reads or writes asks [now]. *)

type by =
  | The_server  (** the page stays as it is *)
  | Both_sides  (** the browser draws it once more *)

(** [during by draw] is [draw ()], with [now () = Some by] in it. *)
val during : by -> (unit -> 'a) -> 'a

(** What the server does on the way, such as the query of a publication: nothing is drawn in there. *)
val aside : (unit -> 'a) -> 'a

(** [None] while nothing is drawn. *)
val now : unit -> by option

(** Raises [Invalid_argument] while something is drawn: a page is drawn for each visitor, for each crawler, and again when it asks for data, so whatever is
    changed there is changed each time. [what] is what would have been done, ["Order.create"]. *)
val no_change : string -> unit
