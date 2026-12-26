(** What a value is, said once: {{:https://ocaml.org/p/burrow/latest/doc} burrow} describes it, and [[@@deriving model]] writes it from a record. Here are the lists
    of values, too, that a method and a publication take. *)

include module type of struct
  include Burrow_sift.Sift
end

(** {1 What a method takes} *)

type 'a args

val a0 : unit args
val a1 : 'a t -> 'a args
val a2 : 'a t -> 'b t -> ('a * 'b) args
val a3 : 'a t -> 'b t -> 'c t -> ('a * 'b * 'c) args

val also : 'a t -> 'b args -> ('a * 'b) args
(** One more in front of the others, as many as there are: [also string (also int a0)]. *)

val encode_args : 'a args -> 'a -> Bson.t list
val decode_args : 'a args -> Bson.t list -> ('a, string) result
