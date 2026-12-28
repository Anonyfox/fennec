(** An app that is being worked on, from a save to all that follows of it.

    {[
      match Live.create places ~ask ~settings ~tell () with
      | Error why -> print_endline why
      | Ok live ->
        Live.start live;
        while true do
          ignore (Unix.select (Watch.ready watch :: Live.waiting live) [] [] 0.2);
          (match Watch.changed watch with [] -> () | files -> ignore (Live.save live files));
          List.iter print (Live.step live)
        done
    ]}

    Nothing here waits. The types are checked first; the tests that the save concerns, the open pages and the next server follow at the same time. *)

type t

val create : Fennec_loop.Side.places -> ?known:string -> ?build:(string list -> unit) -> ask:(string list -> string) -> settings:(string * string) list -> tell:(string -> unit) -> ?instead_of:t -> unit -> (t, string) result
(** Once dune has built all and rests: see {!Fennec_loop.Warm.create}, of [known] too. With [build] it has built only what the app stands on, and the server starts by itself once all is compiled. [settings] are the server's, and [tell] hands a line to the one that runs, by its control socket.
    [instead_of]: another one, which is over with that. Its server and its places go on here, and since anything can be otherwise now, all tests run.
    @raise Failure when the app is not made as Fennec makes one *)

val listen : t -> keep:int list -> Unix.file_descr list -> unit
(** See {!Fennec_forks.Forks.listen}. *)

val settings : t -> (string * string) list -> unit
(** Others from the next server on. *)

val start : t -> unit
(** The server, for the first time or because somebody wants another one. *)

val tell_visitors : t -> string -> unit
(** Until the next server starts, whoever comes gets this answer and does not wait. *)

val save : t -> string list -> [ `Begun | `Unknown ]
(** See {!Fennec_loop.Warm.save}. *)

type served = Nothing | Styles | Page | Patched  (** the open pages have taken it over *) | Server  (** a new one, and the pages are loaded again *)

type tested = { result : Fennec_forks.Test_run.result; ms : float }

type event =
  | Compiled of Fennec_loop.Warm.answer
  | Served of { what : served; wrong : Fennec_loop.Side.wrong list; ms : float }  (** what became of the last save, for whoever looks at the app; [ms] since that save *)
  | Tested of tested option  (** those that all saves concern since they passed the last time, so one that fails is there again after each save; [None]: there are none *)
  | Started of int  (** a server, by its pid *)
  | Line of string  (** the server has written this *)
  | Ended of Unix.process_status  (** the server, by itself *)
  | Broken of string  (** the packages could not be loaded *)

val waiting : t -> Unix.file_descr list
val step : t -> event list

val is_working : t -> bool
(** On what was saved. *)

val is_up : t -> bool
(** The server that has the last save says that it listens. *)

val dune_has_built : t -> [ `Same | `Otherwise of string list | `Anew ]
(** Dune has built the files as they are, without an error, and nobody is working on anything. [`Same]: all means the same. [`Otherwise]: these files are not what was made here, or were not made here at all, as
    after a save that was [`Unknown]; dune's count from now on, and what follows of them comes with the next {!step}. [`Anew]: the framework, a package or this program is
    another one, or its dune says something else or it has another set of scripts, so all has to begin anew with {!create}. *)

val warm : t -> Fennec_loop.Warm.t

val foundation : t -> string list
(** The files that it stands on and that are not the project's: this program, the compiler, the packages. *)

val other_foundation : t -> string list
(** Those that have been written since. *)

val close : t -> unit
