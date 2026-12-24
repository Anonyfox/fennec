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
    - [?source] is an in-process fetcher, consulted before the co-located {!Fur.Data.local}
      registry. *)
val handler :
  ?styles:string -> ?head_extra:string -> ?source:(string -> string option) -> mounts:Fur.mount list ->
  string -> (unit -> [> `Html of int * string ]) option

(** One throwaway render of each mount's home page, done at boot. It runs every component's setup
    once, so the {!Fur.Data.local} resources register and their refetch route answers from the first
    request. *)
val warm_data : unit -> unit
