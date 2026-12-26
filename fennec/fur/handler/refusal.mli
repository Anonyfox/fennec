(** What it means when a page, a workflow or a method says no: over HTTP a status, over a socket a code, in a form a line beside a field. *)

(** For all that {!Fur.Missing}, {!Fur.Forbidden} and {!Fur.Invalid} do not say, such as a 409. *)
exception Refused of { status : int; headers : (string * string) list; why : string }

(** [mistakes] are those of a form or a body, each with its field. *)
type t = { status : int; headers : (string * string) list; why : string; mistakes : Sift.error list }

(** Nothing for an exception that is a failure and no refusal. *)
val of_exn : exn -> t option
