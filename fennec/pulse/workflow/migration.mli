(** What is done to data that is already out there: [migrations/] of an app, and what a program does with it when it starts.

    A migration runs once in each database, before the first request, in the order of the dates; of several servers one runs them, and the
    others wait. Each is one transaction, together with the note that it is done. If one fails, nothing of it stays, and the new server
    does not start: the old ones go on. *)

(** {1 In a file of [migrations/]}

    A migration sees documents as they lie there, since the types of the app are already those of afterwards:
    {[
      (* migrations/prices_in_cents.ml *)
      let in_cents row =
        match Bson.get_float row "euros" with
        | Some euros -> Fennec.Migration.[ set [ ("price", Bson.int (Float.to_int (euros *. 100.))) ]; unset [ "euros" ] ]
        | None -> []

      let%test "nine euros are 900 cents" = …

      let%migration "2026-12-26" = Fennec.Migration.each "products" in_cents
    ]}

    [let%migration[@background]] runs after the start, while the server answers: for all that takes longer than seconds. {!each} then goes in
    portions, and after a restart on from where it was. The app has to get along with both kinds of rows meanwhile.
    [let%migration[@by_hand]] runs only when somebody says so: [./shop run prices_in_cents], and with [--dry] it says what it would change.
    [let%migration[@compatible]] is one that the version before can live with, so that one may still be started again.

    [let%ensure "the plans" = …] is for data that belongs to the code, such as the plans that can be bought. It runs at each start, after the
    migrations, so it writes with [Pulse.save] or [Pulse.upsert] what should be there. *)

type change

val set : (string * Bson.t) list -> change
(** Fields, also below others: [set [ ("address.city", Bson.str "Berlin") ]]. *)

val unset : string list -> change

val delete : change
(** The row goes. *)

val each : string -> ?where:Bson.t -> (Bson.t -> change list) -> unit
(** [each "products" change] asks for each row of the collection what changes, [[]] if nothing. With [where] only for those rows. The one that
    could not be changed is named in what is raised. *)

(** {1 For the ppx} *)

type how = At_start | In_the_background | By_hand

val register : date:string -> file:string -> written:string -> how:how -> compatible:bool -> (unit -> unit) -> unit
val ensure : file:string -> string -> (unit -> unit) -> unit

(** {1 For [Fennec.serve]} *)

exception Stop of string
(** The program must not go on, and this is why. *)

val at_start : clock:_ Eio.Time.clock -> accept_newer:bool -> unit
(** All that has to be done before the first request.
    @raise Stop if one fails, or if the database has seen migrations of a newer program than this one, unless [accept_newer] *)

val in_the_background : clock:_ Eio.Time.clock -> unit
(** All of the others that run by themselves, one after another. Returns when they are done, here or on another server, or when one has failed,
    which has been told then. *)

val by_hand : clock:_ Eio.Time.clock -> dry:bool -> string -> (string, string) result
(** [by_hand "prices_in_cents"] runs it now, whether it has run before or not, and says what it has changed. *)

val names : how -> string list
val is_pending : unit -> bool
