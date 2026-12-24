(** The server render driver: a request path in, the mounted app's page out.

    [handler ~mounts] is what [Paw.app] serves. It dispatches the path to the mount whose base is the
    longest prefix, renders the page in its own context, and assembles the app's document.
    - Per-request state is isolated, so renders run in parallel on every domain: the data seeds, the
      head tags, the active route, and what the render registered to clean up.
    - A page that asks for no data renders exactly once.
    - With data, each pass fetches what the page asked for and renders again, until it asks for
      nothing new (at most 16 passes). The seeds are embedded for the client's first paint.

    [None] says that no mount claims the path (the endpoint's own 404 follows). Else it is the page, which is
    rendered when it is called: with status 200, or 404 for the app's not-found page ([rest__.mlx]), also when a
    page raises {!Fur.Missing}.

    - [?styles] is inlined into the document's [<style>].
    - [?head_extra] is appended to the rendered head.
    - [?source] gives the values of {!Fur.Data.string} and {!Fur.Data.model} by their address.

    The browser may ask for one value of a page, the {!Fur.Data.local} of a component: then that is the answer, as JSON
    or as text, or a 404 if no component of this page has it. *)
val handler :
  ?styles:string -> ?head_extra:string -> ?source:(string -> string option) -> mounts:Fur.mount list ->
  string -> (unit -> [> `Html of int * string | `Json of int * string | `Text of int * string ]) option
