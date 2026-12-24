(** Saves that change nothing. dune tells only of a file that is another one now, but where the server is down for a
    reason outside of the sources (its port was held, its database was refused) any save is to start it again.

    {[ let saves = Saves.since_now [ "examples/site" ] in
       … if Saves.again saves then start_the_server () ]} *)

(** When each file was last saved, as far as it was looked at. *)
type t

(** Looks at the files below these folders, without the hidden ones, [_build] and [node_modules]. *)
val since_now : string list -> t

(** Whether one was saved since then. True a second after the save, in which dune says whether it builds; the disk is
    looked at once in a second. *)
val again : t -> bool
