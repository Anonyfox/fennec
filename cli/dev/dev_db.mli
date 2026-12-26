(** Which database an app has while it is developed. *)

(** [ensure_dev ~root ~base_port ()] is the default [fennec dev] behavior. If [MONGO_URL] is already
    set it does nothing (an explicit URL — real mongo, [:memory:], or [burrow://] — always wins).
    Otherwise it points [MONGO_URL] at the in-process embedded engine over [<root>/.fennec/db/<base_port>]
    (database [fennec]), with a loopback authority so the framework opens a mongosh endpoint: the
    official 27017 when it is free, else the first free port of the next ten (another dev server may
    hold it — never advertise its port); none free ⇒ no authority, storage only. [free] (default: a
    loopback bind probe) decides whether a port is free. *)
val ensure_dev : ?free:(int -> bool) -> root:string -> base_port:int -> unit -> unit

(** What the app's [.env] says about it, before either of the two is asked. *)
val said_by : (string * string) list -> unit

(** For [fennec console]: unless [MONGO_URL] is set, point it at the dev server's own database for
    [base_port] ([.fennec/db/<port>]) — storage only, no mongosh endpoint (the dev server owns it). *)
val ensure_console : root:string -> base_port:int -> unit

val summary : unit -> string option
(** A one-line summary of the resolved data backend (from [MONGO_URL]) for the dev ready banner —
    [":memory:"], the embedded engine + its [mongosh] URL, or a real server. Or what is wrong with it. *)
