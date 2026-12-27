(** Who is listening on a TCP port, and whether a holder is our own dev server. Used by the
    {!Supervisor} to self-heal a held dev port: reclaim a leftover of OUR server, name a foreign
    one.

    The reclaim path SIGKILLs, so {!is_ours} — the predicate that gates the kill — deliberately
    errs toward NOT-ours: the cost of a miss is a leftover we name instead of auto-killing, vs. the
    cost of a false positive being SIGKILLing the wrong process. *)

(** [(pid, full command)] of every process LISTENING on [port] right now: via lsof + ps, or — when
    lsof is absent or finds nothing on Linux — from /proc (net/tcp{,6}, fd links, cmdline). *)
val listeners : int -> (int * string) list

(** Pure. Does command line [cmd] RUN our server binary [exe]? True iff [argv[0]] is that build
    artifact — matched by its ["_build/…"] tail at a path boundary — so a process that merely
    mentions the path as an argument (an editor, a grep, a log line) is NOT ours. This is the gate
    the reclaim SIGKILL trusts, so it deliberately errs toward NOT-ours. *)
val is_ours : exe:string -> cmd:string -> bool

(** SIGKILL any leftover of our own server [exe] that is holding [port]; [true] iff something was
    killed. Waits briefly after a kill so the port is actually free before the caller retries. *)
val reclaim : exe:string -> int -> bool

(** The first listener on [port] that is NOT ours — a process to name for the user, not kill. *)
val foreign_holder : exe:string -> int -> (int * string) option

(** Sockets at these ports, and the ports that somebody else has. [have]: where we are listening already. *)
val take : Paw.Listener.t -> have:int list -> int list -> Unix.file_descr list * int list

(** The port of an address that the server reported ([http://localhost:9134] → [9134]). *)
val port_of_url : string -> int option
