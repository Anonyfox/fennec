(** The endpoints that a [server.ml] makes, read from its tree: [Fennec.endpoint "web" ~hosts:[ … ] [ Routes.shop ]]. *)

type t = {
  name : string;
  hosts : string list;
  also : (string * string) list;  (** further addresses, each with that of its page *)
  moved : (string * string) list;  (** old addresses, each with the new one *)
  apps : string list;
  computed : string list;  (** the arguments that are no plain lists of texts, so that only the running program knows them *)
}

(** Where each is while the app is developed, one port behind the other from [port] on, as the setting by which links in mails find it. *)
val addresses : port:int -> t list -> (string * string) list

(** In the order in which [serve] has them. None if it is no OCaml yet: whoever builds is told of that. *)
val read : string -> t list
