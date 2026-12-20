(** The sitemap a search engine reads — [/sitemap.xml] in the sitemaps.org protocol, so a site's real
    pages (every live job, every article) are found without being crawled link by link. An app lists its
    pages as [(path, last modified)]; the URLs come out absolute ({!Url.absolute}: the dev port under
    [fennec dev], the public host in production), escaped, and capped at the protocol's 50 000.

    {[
      |> Paw.get "/sitemap.xml" (Paw.Sitemap.serve (fun () ->
           Sitemap.page "/" :: List.map (fun j -> Sitemap.page ~modified:j.updated_at ("/job/" ^ j.slug)) (live ())))
    ]}

    Point robots.txt at it: [Sitemap: https://example.com/sitemap.xml]. *)

(** One page: its path (or an absolute URL), when it last changed (Unix seconds), and optional hints. *)
type entry = { loc : string; modified : float option; changefreq : string option; priority : float option }

(** [page ?modified ?changefreq ?priority path] — an entry. [changefreq] is one of the protocol's
    words (["daily"], ["weekly"], …); [priority] is clamped into 0.0–1.0. *)
val page : ?modified:float -> ?changefreq:string -> ?priority:float -> string -> entry

(** The protocol's limit of URLs per sitemap; entries past it are dropped. *)
val max_urls : int

(** [render ?endpoint entries] — the [urlset] document. A path is made absolute under [endpoint]'s base
    (default: the primary endpoint); an entry already absolute ([http://…]/[https://…]) is kept. *)
val render : ?endpoint:string -> entry list -> string

(** [serve ?endpoint entries] — a handler answering the document as [application/xml], computed per
    request (the list is live: a job that went live a second ago is in it). *)
val serve : ?endpoint:string -> (unit -> entry list) -> Conn.t -> Conn.t
