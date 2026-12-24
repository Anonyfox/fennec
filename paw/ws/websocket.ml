(* WebSocket endpoint as a paw. When the request targets [path], answer by upgrading and
   running [setup] on the live channel; otherwise decline. The RFC 6455 handshake/framing is
   the server's job (it sees the pending upgrade on the conn) — so a websocket is just a paw.
   Livereload is built on this same primitive (see Livereload.paw). *)

module Conn = Conn

let make (path : string) (setup : Ws_channel.t -> unit) : Pipeline.t =
 let path = Paw_path.plain path in
 let upgrade c = Conn.upgrade c setup in
 fun c -> if Conn.path c = path then Conn.enter c upgrade else c
