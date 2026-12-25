(** What [fur.ppx] does to a file, for a ppx that does more: one process for both, and not two that read every file. *)

open Ppxlib

module Tree : module type of Tree
module Style : module type of Style
module For_the_server : module type of For_the_server

(** A whole file with components: its elements, [!signal]s, styles, the parameters of its route and its [make]. In a plain [.ml]
    it only looks for elements, and [!r] reads a ref. [for_the_browser] makes the browser's copy, and names the functions beside
    Fur's own that have a part for the server. *)
val component : ?for_the_browser:For_the_server.part list -> structure -> structure

(** Elements alone, for a file that is no component. [scope] comes from {!Style.take}; with [signals], [!s] reads a signal. *)
val lower : scope:string option -> signals:bool -> structure -> structure
