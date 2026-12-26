(** What an installation says to an app: keys, addresses, limits. An app declares one where it is used, at the top of a file, so the server
    knows all of them before it lets anybody in. {!Fennec.setting} and its likes are these.

    {[
      let key = Settings.secret "STRIPE_KEY"
      let charge order = post ~token:(key ()) order
    ]} *)

val setting : ?default:string -> ?dev:string -> string -> unit -> string
val setting_as : (string -> 'a option) -> ?default:string -> ?dev:string -> string -> unit -> 'a
val setting_opt : string -> unit -> string option
val secret : ?dev:string -> string -> unit -> string

(** {1 For the server} *)

val wrong : ?stores:bool -> unit -> string list
(** What keeps this server from being one, a sentence each: what is missing, what cannot be read, and in production a secret that is the one of
    development. An app that [stores] something needs a place for it. Nobody's value is in it. *)

val table : ?stores:bool -> unit -> string
(** All of them with how they are, first the app's, then {!ours}. Without their values. *)

val ours : (string * string) list
(** What Fennec itself reads, and what it does with it. *)

val opened : unit -> unit
(** The server begins now. What is declared later is a mistake, since nobody would hear before a visitor that it is missing. *)
