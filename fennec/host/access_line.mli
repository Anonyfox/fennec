(** The other way of {!Paw.Access.to_compact_json}: a line that a server has written is a request again.

    {[ let () = assert (Access_line.read "hello from the app" = None) ]} *)

(** [None] for a line that is none of these. *)
val read : string -> Paw.Access.t option
