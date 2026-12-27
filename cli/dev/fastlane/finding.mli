(** One problem a dev verdict reports, a build diagnostic or a failing test, with an identity without
    lines, so that it is the same one while edits move it around. *)

(** [key] is the identity, [text] what an agent is shown. *)
type t = { key : string; file : string; text : string }

(** [of_diagnostic ~file ~message ~text]: keyed by [file] + the message's first line with digit runs
    blanked. *)
val of_diagnostic : file:string -> message:string -> text:string -> t

(** A test runner's failure line (["✗  name (ms) (file:line)"] / ["FAIL …"]) as a finding keyed by
    its file + the test's name. [None] for any other line. *)
val of_test_line : string -> t option

val is_test : t -> bool

(** The JSON array an agent event carries under ["findings"]. *)
val to_json : t list -> string
