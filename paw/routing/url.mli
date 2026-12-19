(** The app's own absolute URLs — Meteor's [Meteor.absoluteUrl], per endpoint. An email, a feed, a
    canonical link or a payment provider's return address needs the public base of the site it points
    into, and with several endpoints (a storefront and a back room) each has its own.

    [absolute ~endpoint:"admin" "/stock"] → ["http://localhost:9135/stock"] under [fennec dev], and
    ["https://admin.example.com/stock"] in production. The base of an endpoint resolves, first hit wins:
    + [FENNEC_URL_<NAME>] (the endpoint's name upper-cased, [-] → [_]) — set it per deployment;
    + [FENNEC_URL], for the PRIMARY endpoint (the first one served) only;
    + what the server registered at boot: in development the port each endpoint really listens on; in
      production its exact host (a [~hosts:["shop.example.com"]] endpoint), https when TLS is on;
    + [FENNEC_URL];
    + ["http://localhost"].

    A catch-all endpoint ([~hosts:["*"]]) has no host to derive in production — give it [FENNEC_URL]
    (or [FENNEC_URL_<NAME>]). Lookups are a read of an immutable table; registration happens once. *)

(** [absolute ?endpoint path] — [path] (["/orders/42"], or [""]) under the endpoint's base. Without
    [~endpoint] it is the primary endpoint. A [path] without a leading ['/'] gets one. *)
val absolute : ?endpoint:string -> string -> string

(** [base ?endpoint ()] — the endpoint's base URL, no trailing slash. *)
val base : ?endpoint:string -> unit -> string

(** [register bases] — the framework's hook ([Fennec.serve] calls it once the endpoints listen): the
    (endpoint name, base URL) pairs, primary first. An app never calls it. *)
val register : (string * string) list -> unit
