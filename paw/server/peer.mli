(** The other side of one connection, given up once it takes nothing any more of what it is sent.

    A phone may take an hour for a large file, as long as it takes some of it now and then. But a client that takes not a byte
    for a minute is gone, whether it has vanished, sleeps, or means harm: its connection ends, and its place is free for another one.

    {!Server} has one for each connection, and what is sent and read goes through its {!flow}, TLS too:
    {[
      try
        Eio.Switch.run @@ fun sw ->
        let peer = Peer.watched ~sw ~timeout socket in
        Eio.Flow.copy_string answer (Peer.flow peer)
      with Peer.Gone -> ()
    ]} *)

(** The other side of a connection, and the watch on it. *)
type t

(** What goes both ways and can be closed: a connection of Eio, for one. *)
type socket = [ Eio.Flow.two_way_ty | Eio.Resource.close_ty ] Eio.Resource.t

(** The switch of a connection fails with this when its other side is gone. *)
exception Gone

(** [watched ~sw ~timeout socket] makes [sw] fail with {!Gone} once nothing of what is sent has been taken for two to four times
    [timeout], which is what a client gets for all else, too: see {!Server.run}. *)
val watched : sw:Eio.Switch.t -> timeout:Eio.Time.Timeout.t -> [> Eio.Flow.two_way_ty | Eio.Resource.close_ty ] Eio.Resource.t -> t

(** To read from it and to send to it. *)
val flow : t -> socket

(** What it says first, once that is [whole]. All of it is still to be read. *)
val beginning : t -> whole:(string -> bool) -> string

(** So many bytes have come from it. *)
val came : t -> int
