(** What an empty database of development, or of a test, begins with: [seed/] of an app. A release has none of it.

    {[
      (* seed/demo.ml *)
      let seed () =
        let ada = Accounts.… in
        List.iter (fun title -> ignore (Cards.add ada title)) [ "Dig the main vent"; "Order lantern oil" ]
    ]}

    It fills an empty database, once. One that has something in it already is left alone, and so is one where the seeds have run and somebody has
    deleted everything since. [fennec clean --db] begins anew. If a seed fails, or the server is stopped meanwhile, what it has written is
    removed, and the next start begins again. *)

val register : file:string -> (unit -> unit) -> unit

type database
(** How it was before anything was done to it. *)

val look : unit -> database
(** Before the migrations, which may write their first data themselves. *)

val fill : database -> unit
(** After them.
    @raise Migration.Stop if a seed fails *)
