(** A live websocket as an app sees it: a {!Websocket} paw hands one to its callback for each client.

    [send] a message from any fiber and any domain. It never waits, so one client that reads slowly or not at all holds up nobody
    who tells many of something. Such a client is cut off once 16 MB wait for it beyond the answers to its own messages, and a
    browser connects again.

    Whoever streams more than that to one client waits for it with [flush]:
    {[
      Websocket.make "/export" (fun ch ->
          ch.on_text <- (fun name -> Seq.iter (fun row -> ch.send row; ch.flush ()) (rows_of name)))
    ]} *)

(** One websocket. *)
type t = {
  send : string -> unit;  (** sends a text message, or nothing if the websocket is closed *)
  flush : unit -> unit;  (** waits until the client has taken all that was sent, or the websocket is closed *)
  mutable on_text : string -> unit;
      (** set it to hear of each message, one after the other. If it raises, the log has the failure and the websocket is closed. *)
  mutable on_close : unit -> unit;  (** set it to hear, once, that the websocket is closed, however that came *)
  mutable may_stay : unit -> bool;
      (** set it to be asked every thirty seconds, for as long as somebody is signed in, for example. Once it says no, the websocket is
          closed. A browser connects again, as whoever it is by then. *)
}
