(** One live websocket on the server's side, from the handshake to its end: it hands the messages of the client to the app and
    sends what the app has for the client.

    Sending never waits, so one client that reads slowly or not at all holds nobody up. It is closed with 1013 (Try Again Later)
    once 16 MB wait for it beyond what it has asked for itself. A client that gives no sign of life for two minutes is gone; it is
    asked with a ping every thirty seconds.

    {!Server} runs it for each connection that a {!Websocket} paw has upgraded:
    {[
      try Eio.Switch.run @@ fun sw -> Eio.Buf_write.with_flow flow @@ fun w -> Ws_connection.serve ~sw ~clock ~pmd ~failed r w setup
      with Ws_connection.Gone -> ()
    ]} *)

(** The switch of a connection fails with this when the other side is gone, or does not take the last that it is told. *)
exception Gone

(** [serve ~sw ~clock ~pmd ~failed r w setup] lets [setup] register the app's callbacks, and returns when the websocket is closed. By
    then the app's [on_close] has run, once, and nothing waits any more. [sw] is the switch of this one connection.
    @param ping_every how often the client is asked whether it is there, in seconds (30)
    @param pmd whether permessage-deflate was agreed on
    @param failed hears of what the app's callbacks raise. A client whose message failed so is closed with 1011. *)
val serve :
  sw:Eio.Switch.t ->
  clock:_ Eio.Time.clock ->
  ?ping_every:float ->
  pmd:bool ->
  failed:(exn -> Printexc.raw_backtrace -> unit) ->
  Eio.Buf_read.t ->
  Eio.Buf_write.t ->
  (Ws_channel.t -> unit) ->
  unit
