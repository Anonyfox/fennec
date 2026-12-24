(** Deterministic console paths, shared by the side that LISTENS (the in-server engine, via the env it
    is handed) and the side that CONNECTS (the [fennec console] command). Deriving the socket path from
    the project root and its database means a console started for that data is always found again —
    the basis for "attach to the running one if it exists" — and a console on OTHER data (a test's
    sandbox, another port's dev DB) is never attached to by mistake. *)

(** The address of the same data, without the endpoint for mongosh that a [burrow://] address with a host and a port has: the dev
    server has that one, and a console beside it cannot. [burrow://localhost:27017/abs/path] is [burrow:///abs/path]. *)
val without_endpoint : string -> string

(** [socket ~root ~db] — the unix-socket path the console engine listens on for project [root] over the
    database [db], the resolved [MONGO_URL], with an endpoint or without. {!temporary}, named by a digest. *)
val socket : root:string -> db:string -> string

(** The file that the console listening on [socket] writes its output to: what the app prints, for whoever is connected to show. *)
val log : socket:string -> string

(** A path for a unix socket of this name: in the temporary folder, or in [/tmp] when that lies too deep, since the system takes
    104 bytes at most. *)
val temporary : string -> string
