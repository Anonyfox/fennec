(** The islands boot — the client half of {!Fur.Island}. Hydrates every [<fennec-island>] marker on
    the page in place, each from the props JSON the server wrote, as its own reactive root; the rest of
    the page stays the server's HTML (no router, no app shell). A nested island is hydrated by its
    outer one. A marker naming an unknown island, or carrying props that don't decode, is left as
    server HTML with a console warning — never a broken page. The generated islands bundle calls
    [start] with every island in [web/components]. *)

(** Hydrates every marker on the page, by these islands. *)
val start : Fur.Island.packed list -> unit
