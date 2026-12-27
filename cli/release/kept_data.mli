(** Whether the data of the last release and this one fit together.

    A row that does not fit its type is left out wherever it is read. So what this version asks for, and the one before did not write, needs a migration.
    And while this one comes up the one before still runs: what that one cannot read is missing on its pages. *)

module Shapes = Fennec_pulse_sift.Shapes

type t = {
  from_before : string list;  (** what lies there, and this version leaves out *)
  for_before : string list;  (** what this version writes, and the one before leaves out *)
}

val compare : before:Shapes.t -> now:Shapes.t -> t

val told : t -> string option
(** For a person. None if all fits. *)

val file : string

val before : home:string -> Shapes.t option
(** What git has of {!file}, so what is out there and not what was built an hour ago; without git, the file. None at the first release. *)

val keep : home:string -> string -> unit
(** The file for the next one. *)
