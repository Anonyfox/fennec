(* A live websocket as an app sees it. Only functions, so that paws and the realtime layer can speak of it without a server. *)

type t = {
  send : string -> unit;
  flush : unit -> unit;
  mutable on_text : string -> unit;
  mutable on_close : unit -> unit;
  mutable may_stay : unit -> bool;
}
