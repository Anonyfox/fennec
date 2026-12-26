(** An app of [web/apps/], as [Routes] has it. *)

type t = {
  mount : Fur.Mount.t;
  styles : string;  (** of the components, for the head of each page *)
  pages : (string * Paw.t option) list;
      (** the addresses, in the order in which they are asked: with what answers there by itself, or without it if the page is one of those that the
          browser takes over *)
}

(** All addresses of these apps, each by its own page, and below the base of an app its [not_found] for the rest.
    @param head more for the head of each page
    @raise Invalid_argument for two apps with the same base *)
val add : ?head:string -> t list -> Paw.Endpoint.t -> Paw.Endpoint.t
