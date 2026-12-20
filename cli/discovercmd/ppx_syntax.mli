(** The ppx surface as discover items: each piece of syntax a ppx accepts, documented by a doc comment
    that leads with the syntax as code (see the implementation's header). *)

(** [extract ~package ~library ~file ~contents] — the [Syntax] items a ppx source documents, and the
    documented example of each as its Example evidence, and the names it accepts but left undocumented (the snapshot build fails on those). *)
val extract :
  package:string -> library:string -> file:string -> contents:string ->
  Discover_model.public_item list * Discover_model.evidence list * string list

(** [usage_token head] — what a use of the syntax looks like in source ([let[@cron]] → ["[@cron"],
    [[%q]] → ["[%q"], [let%test] → ["let%test"]), to find its evidence. *)
val usage_token : string -> string
