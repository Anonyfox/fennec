(** Query strings, built and parsed the same on the server and in the browser ([Fur.Url]): a link
    carrying filter state, a [?next=] back to the page.

    {[ <a href=(Fur.Url.with_query "/search" [ ("q", q); ("region", region); ("page", "") ])>…</a>
       (* "/search?q=salt%20flats" — what is unset stays out of the URL *)
       "/login?next=" ^ Fur.Url.encode here ]} *)

(** Percent-encode one URL component (a query value, a path segment): everything but RFC 3986's
    unreserved [A-Z a-z 0-9 - _ . ~] becomes [%XX]. *)
val encode : string -> string

(** Read [%XX] escapes and ['+'] as a space (the form-urlencoded convention); a malformed escape stays
    literal, and U+FFFD stands for bytes that are no UTF-8. *)
val decode : string -> string

(** [query pairs] — ["k=v&…"], each side encoded. A pair whose value is [""] is left out: a filter at
    its default does not clutter the URL. *)
val query : (string * string) list -> string

(** [with_query path pairs] — a link with query parameters: [path ^ "?" ^ query pairs], or [path] alone
    when nothing is set. *)
val with_query : string -> (string * string) list -> string

(** A query string (without the [?]) → decoded pairs, in order; a bare key binds to [""]. *)
val parse : string -> (string * string) list
