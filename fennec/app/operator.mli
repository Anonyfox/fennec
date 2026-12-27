(** What somebody asks of a finished server on its command line. *)

type t =
  | Serve of { accept_newer : bool }
  | Migrate of { accept_newer : bool }
  | Run of { migration : string; dry : bool }
  | Accounts of string list
  | Settings
  | Collections
  | Check
  | Say of string  (** what there is *)
  | Refuse of string

val asked : string list -> t
(** Of the arguments, without the name of the program. *)
