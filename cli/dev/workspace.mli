(** What dune says of the project. It takes dune a second, so whoever only wants to know where the app is asks {!App}. *)

(** Its executables and libraries, their modules and folders, and what they need. Or why dune does not say it. *)
val describe : unit -> (Csexp.t, string) result
