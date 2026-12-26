(** Addresses that a page once had, each with the one that it has now: [("/products/:id", "/p/:id")], [("/blog/*", "/articles/*")], or a whole one of another site. The
    query comes along. Search engines and browsers keep the answer (301, and 308 where something is sent).
    @raise Invalid_argument for a new address that nobody has, and for a hole in it that the old one lacks *)
val add : (string * string) list -> Web_app.t list -> Paw.Endpoint.t -> Paw.Endpoint.t
