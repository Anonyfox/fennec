(** The stub's write surface — {!Method.sim_writes} over the client merge store.
    A method stub's inserts/updates land as the sim sub's top-precedence field writes (instant UI),
    removes tombstone via {!Merge_store.sim_hide}, and the whole simulation rolls back to server
    truth with one [sub_stopped] when the method's [updated] arrives. Insert ids mint from the
    call's [seed] per collection, matching the server's seeded minting (STRING-id collections
    converge; a MONGO ObjectId insert swaps once at reveal). Pure — simulations unit-test natively.

    {[ (* the DDP client runs a method's stub against the merge store as an optimistic sim *)
       let w = Sim.writes (Live.store t.live) ~sim:simid ~seed in
       let task = Sim.insert_t w Task.collection { id = ""; title = "buy milk"; body = "" } in
       ignore task.id   (* server's [updated] later rolls the sim back to truth via [sub_stopped] *) ]} *)

(** Typed optimistic insert for stubs: validates with the SAME checks the server enforces (instant
    offline form errors, zero duplicated logic); an invalid value raises — contained by the
    stub-failure machinery (logged, simulation skipped, server decides). Empty [_id] = mint. Returns
    the value as the server's [create] does: with its [_id]. *)
val insert_t : Method.sim_writes -> 'a Def.t -> 'a -> 'a

(** Typed optimistic save: a full-document update by [_id] against the cache (mirrors the server's
    $set-by-_id), or an insert of what the cache does not hold and of what has no [_id] yet.
    Validates, and returns the value as the server's [save] does. *)
val save_t : Method.sim_writes -> 'a Def.t -> 'a -> 'a

(** Typed optimistic delete: tombstone the doc by its [_id] for the simulation (server truth restores
    on reveal). Only the value's [_id] is used. *)
val remove_t : Method.sim_writes -> 'a Def.t -> 'a -> unit

(** [writes box ~sim ~seed] registers [sim] (via {!Merge_store.begin_sim}) and returns the write
    surface bound to it. *)
val writes : Merge_store.t -> sim:string -> seed:string -> Method.sim_writes
