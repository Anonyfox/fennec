(** Reading a response body the way a test does. Available in every caliber: [Fennec_hunt.Unit],
    [Fennec_hunt.Http], [Fennec_hunt.Live] and [Fennec_hunt.System] all include it, so an opened test
    module has them in scope. *)

(** [contains hay needle] — is [needle] a substring of [hay]? *)
val contains : string -> string -> bool

(** [count_of hay needle] — how many times [needle] occurs, non-overlapping: the mails in a mailbox
    dump, the rows in a page. [0] for an empty needle. *)
val count_of : string -> string -> int

(** [index_of ?from hay needle] — the first position of [needle] at or after [from], or [None]. *)
val index_of : ?from:int -> string -> string -> int option

(** [all_after hay prefix] — every value that follows [prefix] up to the next ["], in order:
    [all_after body {|href="/job/|}] lists the job slugs a page links to,
    [all_after body {|data-id="|}] its rows' ids. *)
val all_after : string -> string -> string list

(** [url_encode s] — percent-encode one URL component, as a browser would for a query value:
    [goto ("/login?next=" ^ url_encode "/dens/7")]. *)
val url_encode : string -> string
