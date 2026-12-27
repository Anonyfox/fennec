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

val start : fennec:string -> dir:string -> port:int -> unit -> t
(** @raise Failure when it does not serve within ten minutes *)

val agent_dir : t -> string
(** The state directory in which its hooks find it. *)

val mark : t -> int
(** The last thing told until now. *)

val told : ?limit:float -> ?about:string -> t -> after:int -> told
(** The first verdict after a mark, once it is there. *)

val get : port:int -> string -> int * string
(** An address, as a browser gets it: the status, and what is there. *)

val until : ?limit:float -> (unit -> bool) -> bool
(** Asks again every two milliseconds. *)

val stop : t -> unit
