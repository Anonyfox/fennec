(** The frontend side of {!Console_protocol}: a Unix-socket connection to the in-server eval engine.

    Deliberately [Unix]-fd based (not Eio) so the one client works in BOTH the standalone console's own
    [select] loop and the [dev --console] supervisor's synchronous poll loop. *)

(** A connection to a running console engine over its unix socket. *)
type t

(** [connect path] opens the engine's unix socket. @raise Unix.Unix_error if it cannot connect. *)
val connect : string -> t

(** The same over a connection that is there already, with the file that the app's output goes to. *)
val over : ?log:In_channel.t -> Unix.file_descr -> t

(** The underlying fd, for the caller to [select] on alongside stdin. *)
val fd : t -> Unix.file_descr

(** Send one request (a whole frame). *)
val send : t -> Console_protocol.request -> unit

(** Read whatever bytes are available (call when {!fd} is readable) and decode the complete replies
    that result. [`Closed] means the engine hung up. *)
val receive : t -> [ `Replies of Console_protocol.reply list | `Closed ]

(** What the app has printed since this was asked last, [""] if nothing. All that a phrase printed is there when its result
    is, and what it prints on its way from the moment it is printed. *)
val printed : t -> string

(** Close the connection. *)
val close : t -> unit
