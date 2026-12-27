(** Every text in quotes of a script, as OCaml has it: js_of_ocaml writes the bytes of a text as letters of their own. *)
val all : string -> (string, unit) Hashtbl.t
