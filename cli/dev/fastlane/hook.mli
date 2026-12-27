(** What a coding harness runs around its tools: it asks the dev server of the project that the tool is about, and gives the answer in the words of the harness. *)

val before : Payload.t -> unit
(** A tool begins: what is saved from here on can be its doing. *)

val after : harness:Harness.t -> start:(root:string -> files:string list -> string) -> timeout:float -> Payload.t -> string
(** It has ended: what its saves have come to, as soon as that is known, and nothing at once if nothing comes of them. What takes longer than [timeout] is told after the next tool.
    Where no dev server runs [start] can start one, for the files that the tool has named, and says what is to be told of that. *)

val leaving : harness:Harness.t -> timeout:float -> Payload.t -> string
(** The turn ends: what this session has broken and not repaired, which keeps it going. Once for each verdict. *)
