(** The phrases of a script, one at a time: what stands before each [;;], and what is left at the end. A [;;] in a comment, a
    string or a character ends nothing. *)

type t

(** Phrases of what [read] gives, character by character. It is asked for no more than the phrase needs, so whoever writes into
    a pipe has an answer to one phrase before the next is written. *)
val of_reader : (unit -> char option) -> t

(** The next phrase, without its [;;], and the line that it begins in, from 1. [None] at the end. *)
val next : t -> (int * string) option
