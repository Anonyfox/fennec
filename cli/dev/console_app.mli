(** The app's console program: the whole app without its HTTP server, which evaluates what is sent to its socket. Both
    [fennec console] and [fennec dev --console] start one and talk to it.

    {[
      match Console_app.start ~program:"_build/default/console.bc" ~socket with
      | Ok app -> …; Console_app.stop app
      | Error said -> prerr_endline said
    ]} *)

type t

(** Start it and wait until it answers. [Error] has what it printed when it ended instead, or did not answer in a minute. It
    ends with fennec ({!Ending}). *)
val start : program:string -> socket:string -> (t, string) result

(** Whether one answers there. *)
val answers : string -> bool

(** Wait until it has ended by itself. *)
val wait : t -> unit

(** End it. Its socket and what it printed go with it. *)
val stop : t -> unit
