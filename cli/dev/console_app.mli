(** The app's console program: the whole app without its HTTP server, which evaluates what is sent to its socket. Both
    [fennec console] and [fennec dev --console] start one and talk to it.

    {[
      match Result.bind (Console_app.build ~root ~folder:"examples/blog" workspace) (Console_app.start ~socket) with
      | Ok app -> …; Console_app.stop app
      | Error said -> prerr_endline said
    ]} *)

(** Its bytecode, and where the interfaces of what it is linked from lie: a phrase is typed against them. *)
type program = { bytecode : string; interfaces : string list }

(** Build the console of the app in this folder of the project (["."] for the project itself), which has a [console] target.
    The workspace is what {!Workspace.describe} says of it. [Error] has the reason for the user, dune's or that there is no
    such target. *)
val build : root:string -> folder:string -> Csexp.t -> (program, string) result

(** A console that runs. *)
type t

(** Start it and wait until it answers. [Error] has what it printed when it ended instead, or did not answer in a minute. It
    ends with fennec ({!Ending}). Its data is that of [MONGO_URL], or that at the address [database]. *)
val start : ?database:string -> ?settings:(string * string) list -> program -> socket:string -> (t, string) result

(** Whether one answers there. *)
val answers : string -> bool

(** Wait until it has ended by itself. *)
val wait : t -> unit

(** End it. Its socket and what it printed go with it. *)
val stop : t -> unit
