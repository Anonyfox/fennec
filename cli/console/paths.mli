(** Deterministic console paths, shared by the side that LISTENS (the in-server engine, via the env it
    is handed) and the side that CONNECTS (the [fennec console] command). Deriving the socket path from
    the project root and its database means a console started for that data is always found again —
    the basis for "attach to the running one if it exists" — and a console on OTHER data (a test's
    sandbox, another port's dev DB) is never attached to by mistake. *)

(** [socket ~root ~db] — the unix-socket path the console engine listens on for project [root] over the
    database [db] (the resolved [MONGO_URL]; a [burrow://] authority is ignored, so the dev server's
    URL and a bare one for the same files agree). A short name under the temp dir (socket paths are
    length-capped), keyed by a digest. *)
val socket : root:string -> db:string -> string
