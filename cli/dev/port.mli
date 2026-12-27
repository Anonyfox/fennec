(** Who is listening on a TCP port, and whether a holder is our own dev server. Used by the
    {!Supervisor} to self-heal a held dev port: reclaim a leftover of OUR server, name a foreign
    one.

    Reclaiming kills, so {!owner} is the one place that says what is ours, and says no when in doubt. *)

(** [(pid, full command)] of every process LISTENING on [port] right now: via lsof + ps, or — when
    lsof is absent or finds nothing on Linux — from /proc (net/tcp{,6}, fd links, cmdline). *)
val listeners : int -> (int * string) list

(** Whose program a command line runs, for the server [exe] of this project (its whole path): one that lies in this project's build folder is [Ours], the server or the
    parent of a [fennec dev]. The parent of a [fennec dev] elsewhere is [Another_project]. Everything else is [Foreign], also an editor that has the file open, and a
    server at the same place of another project. [cwd] says where it was started, for a path that counts from there. *)
type owner = Ours | Another_project | Foreign

val owner : exe:string -> ?cwd:(unit -> string option) -> string -> owner

(** SIGKILL what is [Ours] at this port; [true] iff something was killed. Waits briefly after a kill so the port is free before the caller retries. *)
val reclaim : exe:string -> int -> bool

(** The first listener that is not [Ours]: a process to name for the user, not to kill. *)
val foreign_holder : exe:string -> int -> (int * string) option

(** Whether another project's [fennec dev] has it. *)
val is_another_projects : exe:string -> int -> bool

(** Sockets at these ports, and the ports that somebody has. *)
val take : Paw.Listener.t -> int list -> Unix.file_descr list * int list

(** The port of an address that the server reported ([http://localhost:9134] → [9134]). *)
val port_of_url : string -> int option
