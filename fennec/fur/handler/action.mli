(** What a [let%action] is in the view of its file: its link. Both sides have it, and only the server has what it does
    ({!Fennec_web.Form.acting}).

    {[
      let%action remove ~user me = Team.remove me user; stay ~flash:"Removed" ()
      let view t = … <form method="post" action=(remove ~user:mate.user)><button>"Remove"</button></form>
    ]} *)

(** The name in a link that says which action is meant. *)
val key : string

(** [link "remove" [ ("user", "u1") ]] is [?do=remove&user=u1]: the address of the page that it stands in, so the parts of that
    address and its guards hold for the action too. A component stands on any page, so its actions have an address of their own,
    [/_do/add_to_cart/add?slug=tea], and it says itself who may. *)
val link : ?component:string -> string -> (string * string) list -> string

(** Where an action of a component is. *)
val address : component:string -> string -> string

(** A value as a link or an input has it, written by its codec: digits, the slug of a closed set, [true]. What is no single value,
    and an unticked box, is [None]. *)
val scalar : Bson.t -> string option

(** The same of a typed value, [""] for [None]. *)
val value : 'a Sift.t -> 'a -> string
