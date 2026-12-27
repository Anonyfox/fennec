(** What this package can fetch. *)

val version : string

val address : string
(** The folder on the web in which the programs lie. *)

val programs : (string * string) list
(** The system, such as [linux-arm64], and the BLAKE2b-256 of its program in hexadecimal. *)
