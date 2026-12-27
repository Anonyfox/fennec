(** What a server under [fennec dev] prints, line by line, and how it ended. *)

type parsed =
  | Urls of (string * string) list  (** it listens, at these addresses, each with its name *)
  | Port_busy of int  (** somebody else has this port *)
  | Http of Paw.Access.t  (** a request that it has answered *)
  | Chatter  (** Fennec's own words, or an empty line: nothing to show *)
  | App_log of string  (** what the app itself prints *)

val classify_line : string -> parsed

val ending : Unix.process_status -> string
(** In words: ["exited with code 2"], ["was killed by SIGSEGV"]. *)
