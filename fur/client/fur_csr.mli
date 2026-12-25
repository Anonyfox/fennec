(** What the bundle of an app calls: the browser takes over the page that the server has rendered. What is there stays there, and from then
    on it lives. When it is done, [window.__fur_hydrated] is [true], for tests that have to wait for it. *)

(** [start mounts] takes the app of these whose base the address is below. Links within it are followed without loading a page. *)
val start : Fur.Mount.t list -> unit

(** [start_page ~into view] is for a page by itself, without routes: [view] is what is in the element with the id [into]. *)
val start_page : into:string -> (unit -> Fur.vnode) -> unit

(** What {!start} does first, for whoever hydrates in a way of their own: the data that the page came with is there, and more is fetched
    from the server. *)
val install_data : unit -> unit
