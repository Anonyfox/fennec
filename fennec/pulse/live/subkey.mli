(** Which subscriptions are one: the data that the server puts into a page lies under this key, and the
    browser looks for it there. Pure → native and browser.

    {[ (* SSR and the client derive the SAME storage key for a subscription *)
       let seed_key name params = "ddp:" ^ Subkey.key name params in
       ignore (seed_key "room.messages" [ Bson.str "lobby"; Bson.int 50 ]) ]} *)

(** [key name params] — the key of a subscription to the publication [name] with [params]. *)
val key : string -> Bson.t list -> string
