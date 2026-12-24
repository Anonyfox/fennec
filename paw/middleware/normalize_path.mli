(** Send a request with too many slashes in its path, or with a ["."] or [".."] in it, on to the path that is meant
    ([/foo/ → /foo], [/a//b → /a/b]), so that caches and search engines know one address for each page. It would be
    answered without this, too: {!Conn.path} has one form, however a client writes it. The redirect defaults to [308]
    (permanent, method- and body-preserving, so a POST survives).

    {[ endpoint |> Endpoint.prepend (Normalize_path.make ()) |> … ]} *)

(** Build the paw. [status] is the redirect status (default [308]; use [301] for a classic permanent
    GET redirect). *)
val make : ?status:int -> unit -> Pipeline.t
