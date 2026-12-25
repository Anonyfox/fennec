(** Fur with the models of an app. The parts of an app have [-open Fennec_fur] in their flags, and so {!Fur} is this one there, with
    or without its name in front: all of the library [fur], and where that wants to know the JSON of a value, the {!Sift} codec
    of the model is enough. One description has the documents in the database, what a page loads, and what an island gets. *)

module All : sig
  include module type of struct
    include Fur
  end
  with module Data := Fur.Data
   and module Head := Fur.Head
   and module Island := Fur.Island

  (** What a page loads: the server writes it into the page, and the browser begins with that. *)
  module Data : sig
    include module type of struct
      include Fur.Data
    end

    (** [model codec key ?client_only ~fallback ()] — a TYPED resource over a {!Sift} codec: the seeded or fetched JSON is decoded with
        {!Sift.decode_json}, with all the rules of the model. Rendered on the server and refetchable like {!string}, but
        yielding the typed ['a]. A malformed or invalid payload falls back to [fallback], so a page does not fail on foreign
        garbage. The [codec] is the SAME one that the server's {!Sift.encode_json} has written it with: wire shape = model shape, no second
        serializer. *)
    val model : 'a Sift.t -> string -> ?client_only:bool -> fallback:'a -> unit -> 'a t

    (** [model_local codec name ~fallback fetcher] — a typed value, declared in the component that shows it. It goes to the browser as
        {!Sift.encode_json} writes it. *)
    val model_local : 'a Sift.t -> string -> fallback:'a -> 'a Server_only.t -> 'a t

    (** What the ppx makes of {!model_local} in the browser's copy. Not for you. *)
    val model_local_client : 'a Sift.t -> string -> fallback:'a -> 'a t
  end

  (** Document [<head>] management: components set metadata (title, OG tags, links) at any nesting depth, and the deepest wins. *)
  module Head : sig
    include module type of struct
      include Fur.Head
    end
    with module Tag := Fur.Head.Tag

    module Tag : sig
      include module type of struct
        include Fur.Head.Tag
      end

      (** Schema.org structured data from a document value: [Bson.doc [ ("@type", Bson.str "Product"); … ]]. *)
      val json_ld : Bson.t -> tag
    end

    (** [Head.json_ld (Bson.doc [ ("@context", Bson.str "https://schema.org"); ("@type", Bson.str "Product"); … ])]
        — structured data for search results (a [<script type="application/ld+json">]). It is
        valid JSON whatever the strings hold, and a ["</script>"] inside a description can't break out. *)
    val json_ld : Bson.t -> unit
  end

  (** Partial hydration for server-rendered pages: hydrate a component in the browser while the rest of the page stays static HTML. A
      page without an island ships no JavaScript at all. *)
  module Island : sig
    include module type of struct
      include Fur.Island
    end

    (** [v __FILE__ codec make] — declare the component (its [make (p : props) ()]) an island: [codec] is that of its props, a model like
        any other ([type t = { deck : string list } [@@deriving model]]). *)
    val v : string -> 'p Sift.t -> ('p -> unit -> unit -> vnode) -> 'p t
  end
end

include module type of struct
  include All
end

module Fur = All
