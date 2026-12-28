(** What fennec dev takes back when it ends. Whatever is started says at that place how it is ended, so that a Ctrl-C leaves
    nothing behind at any moment, the first build included.

    {[
      Ending.on_signals ();
      let worker = start_worker socket in
      Ending.add (fun () -> stop worker; Sys.remove socket)
    ]} *)

(** To be done at the end. What was added last is done first. *)
val add : (unit -> unit) -> unit

(** Ctrl-C, a [kill] and a closed terminal lead to {!now}, Ctrl-C after [by_hand]. *)
val on_signals : ?by_hand:(unit -> unit) -> unit -> unit

val has_begun : unit -> bool

(** Do it all and leave, with 0 or the exit [code] of what went wrong. A second call, a second Ctrl-C, leaves at once.
    What is to be done [instead] of leaving becomes another program. *)
val now : ?code:int -> ?instead:(unit -> unit) -> unit -> 'a
