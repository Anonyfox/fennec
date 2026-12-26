(** Of all servers of an app one does something, and the others wait until it is done, or until that one is gone. *)

exception Lost
(** Another server has it now: this one had not been heard of for {!patience}. *)

val patience : float
(** So many seconds a server that does not end properly keeps the others waiting. In development, where it ran on this machine, nobody waits
    for a process that is gone. *)

val hold : clock:_ Eio.Time.clock -> ?waiting:(unit -> unit) -> string -> ((unit -> unit) -> 'a) -> 'a
(** [hold ~clock name f] runs [f] once nobody else has [name], and gives it back when [f] is done or has raised. [f] can ask whether it still has
    it: what it is given raises {!Lost} if not. When that is noticed meanwhile [f] is cancelled. [waiting] is called once if somebody has it.

    No clock of another machine is trusted. Who has it counts on, and whoever waits looks whether that goes on. *)
