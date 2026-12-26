(** An app of [web/apps/], as [Routes] has it. *)

(** What is at an address: a page that the app draws; one that answers by itself, its form and its buttons too; or what is for machines, by
    the method of HTTP, with what an API says of it. *)
type page = Drawn | Page of Paw.t | Address of (string * string option * Paw.t) list

type t = {
  mount : Fur.Mount.t option;  (** its pages; an app that only machines use has none *)
  styles : string;  (** of the components, for the head of each page *)
  pages : (string * page) list;  (** the addresses, in the order in which they are asked *)
}

(** All addresses of these apps, each by its own page, and below the base of an app with pages its [not_found] for the rest.
    What an app without pages does not have is the server's to say, see [~on_error] of {!Fennec.serve}.
    @param head more for the head of each page
    @raise Invalid_argument for two apps with the same base *)
val add : ?head:string -> t list -> Paw.Endpoint.t -> Paw.Endpoint.t

(** A part of the address of this request, as [~id] in [let get ~id conn] of [orders/id_.ml]. *)
val part : Paw.Conn.t -> string -> string
