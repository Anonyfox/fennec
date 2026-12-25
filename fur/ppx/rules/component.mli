(** A file that is a component, [web/components/counter.mlx]:

    {[
      let make ~start () =
        let count = signal start in                                      (* the setup: once for each counter on the page *)
        <button onClick=(count := !count + 1)>{!count}</button>          (* the markup: again whenever [count] changes *)
    ]}

    {!Fur.comp} takes a function that does the setup and gives the one that makes the markup. Nobody has to write the second:
    here it is put around what the body ends in. Without props and setup, [let view = <p>…</p>] or a [<template>] is all of it. *)

open Ppxlib

(** Gives a file and each module in it its [make]. After {!Jsx.lower}. *)
val shape : structure -> structure

(** [<template>…</template>] is the [view]. Before {!Jsx.lower}. *)
val templates : structure -> structure

(** Names the parameters of the route that a file stands for: [id] in [products/id_.mlx]. *)
val with_params : structure -> structure
