(** One problem a dev verdict reports — a build diagnostic or a failing test — with a LINE-FREE
    identity, so the same problem keeps its key while edits move it around, and the sessions whose
    edits introduced it ([by]; empty = no session claimed it, e.g. a human's edit). *)

(** [key] is the identity, [text] what an agent is shown. *)
type t = { key : string; file : string; text : string; by : string list }

(** [of_diagnostic ~file ~message ~text]: keyed by [file] + the message's first line with digit runs
    blanked; [text] is what an agent is shown. *)
val of_diagnostic : file:string -> message:string -> text:string -> t

(** A test runner's failure line (["✗  name (ms) (file:line)"] / ["FAIL …"]) as a finding keyed by
    [lib] + the test's name. [None] for any other line. *)
val of_test_line : lib:string -> string -> t option

(** The JSON array an agent event carries under ["findings"]. *)
val to_json : t list -> string

(** The findings of one journal event line ([[]] when it carries none). *)
val of_event_line : string -> t list
