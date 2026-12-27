(** What a coding harness runs around its tools: it asks the dev server of the project that the tool is about, and gives the answer in the words of the harness. Where none runs
    all of them are silent at once.

    [dir] is the state directory of that server, if it is not the one of the project. *)

val before : ?dir:string -> Payload.t -> unit
(** A tool begins: what is saved from here on can be its doing. *)

val after : ?dir:string -> harness:Harness.t -> timeout:float -> Payload.t -> string
(** It has ended: what its saves have come to, as soon as that is known, and nothing at once if nothing comes of them. What takes longer than [timeout] is told after the next tool. *)

val leaving : ?dir:string -> harness:Harness.t -> timeout:float -> Payload.t -> string
(** The turn ends: what this session has broken and not repaired, which keeps it going. Once for each verdict. *)
