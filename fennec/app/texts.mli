(** {!Fennec_texts}, and what a server has to say about whose language it is. *)

include module type of Fennec_texts

val during : string -> (unit -> 'a) -> 'a
(** In this language, whoever asks: what is written to somebody else, and in a test. *)

val for_somebody : string option -> (unit -> 'a) -> 'a
(** The same, or in that of the visitor. *)
