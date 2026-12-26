(** What dune says of the project. It takes dune a second, so whoever only wants to know where the app is asks {!App}. *)

(** Its executables and libraries, their modules and folders, and what they need. Or why dune does not say it. *)
val describe : unit -> (Csexp.t, string) result

(** The libraries with tests in their code, by folder and name, also where the program that runs them is not built yet. [None] where this dune
    cannot tell. *)
val inline_tests : root:string -> (string * string) list option

(** What {!inline_tests} runs, for a caller that does so in the background. {!inline_tests_of} reads the answer. *)
val describe_tests : root:string -> string list

(** The libraries in the answer to {!describe_tests}. *)
val inline_tests_of : Command.ended -> (string * string) list option
