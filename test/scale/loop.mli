(** A running [fennec dev], asked as an agent and as a browser ask it. *)

type t

(** What was told about a save. *)
type told = {
  kind : string;  (** [reload], [css], [idle], [build_failed], … as the journal has it *)
  summary : string;
  wrong : string list;  (** the files that do not compile *)
  failing : string list;  (** the names of the tests that ran for it and failed *)
  passed : int;
  failed : int;
  build_ms : int option;  (** what dune's own part took *)
}

val write : string -> (string * string) list -> unit
(** The files of an app into a folder, only those that are not like that already. *)

val files_below : root:string -> string -> string list
(** The files in a folder of the project, by their paths in it. *)

val read : string -> string
(** [""] for a file that is not there. *)

val start : ?is_right:bool -> fennec:string -> dir:string -> port:int -> unit -> t
(** Once it serves, or has said what is wrong, which is a failure unless the files are known not to be right.
    @raise Failure when it does neither within ten minutes *)

val mark : t -> int
(** The last thing told until now. *)

val told : ?limit:float -> ?about:string -> t -> after:int -> told
(** The first verdict after a mark, once it is there. *)

val get : port:int -> string -> int * string
(** An address, as a browser gets it: the status, and what is there. *)

val until : ?limit:float -> (unit -> bool) -> bool
(** Asks again every two milliseconds. *)

val begun_again : t -> after:int -> int
(** Waits until it has started itself again after this event, and gives the last one of before. *)

val stop : t -> unit
(** @raise Failure when it could not go on by itself at some time and left it to dune: nothing of that is wrong, only slow, so nobody else would see it *)
