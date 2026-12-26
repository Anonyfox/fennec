(** A page that answers its address by itself, [web/apps/shop/order.mlx]: one with a [load], with a [submit], or with both.

    [load] fetches what the page shows, and [view] gets that; without a [load] it gets what [access] has proved. [submit] gets what [access] has proved and
    the form, a [type t] with a codec, and [view] the form behind its data. All that is the server's.

    A page with a [load] and a [type t] but without a [submit] is live: it goes on in the browser, with that [t]. The server's copy gets [serve], which
    answers in the frame of its app, and the browser's gets [boot], which takes the page over. Of all others the browser gets nothing but the types. *)

open Ppxlib

(** What [view] of such a page, or of one that is only drawn, is called with: what [access] has proved. *)
val view_of_the_proof : at:string list -> structure -> structure

(** What [error.mlx] shows, with what it wants to know of [~status] and [~why]. *)
val view_of_an_error : structure -> structure

(** @param at the parts of this address that change *)
val lower : browser:bool -> live:bool -> at:string list -> chrome:Chrome.t -> structure -> structure
