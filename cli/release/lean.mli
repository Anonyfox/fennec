(** Whether a built server has test code in it. The names of the modules that a program links stand in its file, so this reads the
    file and needs no tool of the platform. [fennec release] asks it before anything ships. *)

(** What must not occur: anything of hunt, also the little that runs a [let%test], and yojson, which only tests and the [fennec]
    command use. *)
val forbidden : string list

type verdict =
  | Clean
  | Leaked of string list  (** these of {!forbidden}, in its order *)

(** The verdict on the bytes of a program. *)
val needles_in : string -> verdict

(** The verdict on a program, or why it could not be read. *)
val scan : exe:string -> (verdict, string) result
