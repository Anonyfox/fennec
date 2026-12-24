(** Puts an answer on the wire: one that is in memory, a file, or what is made while it is sent.

    {[
      Response_writer.whole w (Http.text "hi") ~keep_alive:true;
      match Response_writer.stream w flow ~fs ~req ~resp ~keep_alive ~sent:(ref 0) (File ("/tmp/hares.csv", "text/csv")) with
      | Whole -> next ()
      | Cut _ -> close ()
      | Nothing _ | Refused _ -> not_found ()
    ]} *)

(** An answer that is in memory, as {!Responder.finalize} leaves it. It stands in the buffer then, and goes out with a flush. *)
val whole : Eio.Buf_write.t -> Http.response -> keep_alive:bool -> unit

(** How a stream has ended. *)
type ended =
  | Whole  (** the next answer can follow on the same connection *)
  | Cut of string option
      (** The connection has to be closed: this is how the client learns that there is no more, and that something is missing. With
          the reason, if something has failed. *)
  | Nothing of (exn * Printexc.raw_backtrace) option
      (** Nothing was sent, not even the head: there is no such file, or it is there and cannot be opened, for this reason. *)
  | Refused of string  (** Nothing was sent: this name of a file could lead out of its folder. *)

(** Sends the status and the headers of [resp], and then what the stream has, as far as the client takes it. To a HEAD request
    only the first two. [flow] is what [w] writes to.
    @param sent so many bytes of the body went out, also when the client goes away in between *)
val stream :
  Eio.Buf_write.t ->
  _ Eio.Flow.sink ->
  fs:_ Eio.Path.t ->
  req:Http.request ->
  resp:Http.response ->
  keep_alive:bool ->
  sent:int ref ->
  Conn.stream ->
  ended
