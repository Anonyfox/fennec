(** [./server check]: whether this program is a server at all, before anybody is let near it. It starts as in production, on an empty database in memory,
    is asked for each page that needs nothing in its address, and ends. Nothing outside of it is touched: no data, no mail, no job. *)

val prepare : unit -> unit
(** The environment for it, whatever was said: a port that is free, for this machine only, and nobody's database or mail server. *)

val expect : name:string -> hosts:string list -> string list -> unit
(** An endpoint and the addresses of its pages, as patterns. *)

val ask : net:_ Eio.Net.t -> int * string list
(** How many pages have answered, and what is wrong with the others, a line each. *)
