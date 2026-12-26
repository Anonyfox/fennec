(** What an endpoint answers when something goes wrong: a refusal, a failure, an address that there is not.

    The app that the address belongs to says it, with its [error.mlx] in its layout, or with [not_found.mlx] for a 404. Without the layout if that lets this visitor
    not in, or if it fails too. A program, and whoever asks for an address of an app without pages, gets [{"error": …, "status": …}], and the mistakes of what it has sent.
    In development a failure is told, too. *)
val answer : Web_app.t list -> Paw.Conn.t -> Paw.Request_error.t -> Paw.Http.response
