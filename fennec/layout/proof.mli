(** What an [access] proves, by how it is written: whom it lets in, and which parts of an address or which arguments it looks at. The ppx asks it for the
    warning at the save, and [fennec routes] for its table, so both say the same. *)

type who =
  | Everybody  (** [public] *)
  | A_role  (** [may …] or [in_role …]: the app's policy says that these people may *)
  | Somebody  (** [signed_in], or a function of the app *)

type t = {
  who : who;
  looks_at : string list;  (** [access ~id] looks at ["id"], and [~conn] at all there is *)
  opened : bool;  (** [opened …]: the layouts around it are not asked *)
}

(** By the function that it calls: ["Access.own_order"], ["may"]. *)
val who_of : string -> who

(** Of the text of a file, with what stands behind the [=] in one line. *)
val of_source : string -> (t * string) option

(** The parts or arguments that nobody has looked at although not all may have them, for an [access] that is asked after these others, from the outside in. *)
val unproved : t list -> string list -> string list

(** Whether a role is asked for somewhere. Whoever has it may see what all have. *)
val by_role : t list -> bool

val to_string : t -> string
val of_string : string -> t option
