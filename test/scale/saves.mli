(** What people and agents save all day, each kind once. *)

(** What has to be told of it. *)
type outcome = Fine | Wrong_types | Failed_test

type t = {
  name : string;
  budget_ms : int;  (** until it is told, at any size: section 1 of the plan *)
  file : string;
  change : int -> string -> string;  (** the file as it is saved, with a number that no other save has. A file that is not there is [""] *)
  outcome : outcome;
  shown : (string * (int -> string)) option;  (** the address where it can be seen, and what is new there *)
}

val all : apps:int -> area:int -> t list
