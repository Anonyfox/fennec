(** The app's database, which [MONGO_URL] names. Collections are opened by name, from anywhere in the server. *)

type collection
(** One of the app's database, or one in memory. *)

val collection : name:string -> unit -> collection
(** In the app's database. If there is none, each operation says why. *)

val is_there : unit -> bool
(** Whether there is a database: an app without [MONGO_URL] has none. *)

val collection_names : unit -> string list
(** Those that are in it. *)

val in_memory : unit -> collection
(** One of its own, for a test. *)

include Burrow_core.Backend.S with type collection := collection

module Reads = Reads
(** What an answer has read, so that it can be asked for again when that has changed. *)

exception Unusable of { why : string; files : string option }
(** There is an address, and no database behind it: the address has a mistake, or the files, in the folder [files], are damaged or
    from another version of Burrow. *)

val boot : sw:Eio.Switch.t -> net:_ Eio.Net.t -> unit -> unit
(** What [Fennec.serve] does first: opens the database, and the port for mongosh if the address has one, and then runs the
    {!on_boot} steps. A port that is taken is reported, and the app goes on without it.
    @raise Unusable and the app should not start *)

val open_on : Eio.Switch.t -> unit
(** The database alone, for tests: it lives as long as the switch.
    @raise Unusable as {!boot} does *)

val on_boot : (unit -> unit) -> unit
(** For what should be done before the first request, such as indexes. In the order of registration. *)
