(** An app of [web/apps/], as [Routes] has it. *)

(** What is at an address: a page that the app draws; one that answers by itself, its form and its buttons too; or what is for machines, by
    the method of HTTP, with what an API says of it. A page is given the address that it is at. Each with who may open it: the last two ask that by themselves, so that it holds wherever they are
    mounted. *)
type page = Drawn of Who.t | Page of Who.t * (string -> Paw.t) | Address of Who.t * answer list

(** What [post] does, for one: [doc] is what an API says of it, and [takes] how many bytes a body has at most. *)
and answer = { on : string; doc : string option; takes : int option; run : Paw.t }

type t = {
  name : string;  (** its folder *)
  mount : Fur.Mount.t option;  (** its pages; an app that only machines use has none *)
  layout : Who.t;  (** who may open what is in the app, unless a page says that it is {!Who.opened} *)
  lang : unit -> string option;  (** the language of all its pages, or of this visitor, if its layout says one *)
  login : string option;  (** its page for signing in *)
  wrong : (status:int -> why:string -> Fur.Router.page) option;  (** its [error.mlx] *)
  styles : string;  (** of the components, for the head of each page *)
  live : bool;  (** whether something in it is alive in the browser, and so wants a socket *)
  files : string list;  (** its scripts and stylesheets, of which an app that can be installed keeps those that are there *)
  pages : (string * page) list;  (** the addresses, in the order in which they are asked *)
}

(** Its addresses for machines. *)
val addresses : t -> string list

(** Whether anything of these is sent with a form, or belongs to somebody. *)
val takes_forms : t list -> bool

(** All apps that the program has. [Routes] says it. *)
val there_are : string list -> unit

(** Those that no endpoint has shown so far, each with what to do. *)
val unseen : unit -> string list

(** Whether an app that is shown has a page for signing in, and so accounts. *)
val signs_in : unit -> bool

(** All addresses of these apps, each by its own page, and below the base of an app with pages its [not_found] for the rest.
    What goes wrong is answered by {!App_error}.
    A socket of the endpoint is for its live apps, and opens for whoever one of their layouts lets in.
    A guest who may not open something is sent to the login page of that app, or else of another one of these.
    @param head more for the head of each page
    @param also further addresses of pages, each with that of its file: [~also:[ ("/hi/:name", "/greet") ]]. Such a page has a [load] or a [submit], and is
      guarded and framed there as at its own
    @raise Invalid_argument for two apps with the same base, for an [also] of no such page, and for an open page in a layout that shows a proof *)
val add : ?head:string -> ?also:(string * string) list -> t list -> Paw.Endpoint.t -> Paw.Endpoint.t

(** A component with [let%action]s, which its [Who.t] knows with who may: the ppx declares it when the program is loaded, and {!add} gives each action
    its address, {!Fennec_fur_handler.Action.address}. *)
val component : string -> Who.t -> unit

(** A part of the address of this request, as [~id] in [let get ~id ~conn ()] of [orders/id_.ml]. *)
val part : Paw.Conn.t -> string -> string
