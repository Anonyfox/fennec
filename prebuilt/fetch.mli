(** The program [fennec] on this machine: fetched once, and then it lies there. It is known by its checksum, so whatever the web or somebody on the way hands
    out, only the program that belongs to this version is ever started. *)

val home : getenv:(string -> string option) -> string option
(** Where programs that were fetched are kept: [$XDG_CACHE_HOME/fennec], or [~/.cache/fennec]. *)

val place : home:string -> version:string -> checksum:string -> string
(** The file of one program. Two versions lie side by side. *)

val get : from:string -> checksum:string -> string -> (unit, string) result
(** Fetches the packed program at the address [from] into this place, with [curl] or [wget], one of which opam needs too. When several ask at once, one fetches
    and the others wait. The place is empty or has the whole program, never a part of it. *)
