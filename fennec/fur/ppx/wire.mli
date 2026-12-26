(** What goes from the browser to the server and back: the labelled arguments of a method or a publication, [~(card : string)]. A file says their
    types once, in one function, and the others ask for the ones they want by their names. *)

open Ppxlib

type t = (string * core_type) list

val refuse : location -> ('a, Stdlib.Format.formatter, unit, _) format4 -> 'a

(** The arguments of the function [name]. One without a type, or without a name, is an error, since nobody could tell what is sent. *)
val read : name:string -> usage:string -> expression -> t

(** How a value of this type is sent. *)
val codec : core_type -> expression

(** How all of them are sent. *)
val args : loc:location -> t -> expression

(** All of them as one value, and that value taken apart again. Those that none of [uses] asks for have no name there. *)
val values : loc:location -> t -> expression
val pattern : loc:location -> uses:expression list -> t -> pattern

(** A function of them, by their labels, or of [()] where there are none. *)
val taking : loc:location -> t -> expression -> expression

(** One of them, for somebody who asks for it.
    @param source the function that has their types *)
val known : name:string -> source:string -> t -> string * location -> expression

(** Calls the function [name] that is written like this with what it asks for, and with [plain] behind that.
    @param called its name in the file, if that is another one *)
val call : ?called:string -> name:string -> source:string -> usage:string -> plain:expression list -> t -> expression -> expression

(** A function that nobody uses, and that is one letter off a name that means something and is not there, is an error: [let shw me row = …] would hide nothing. *)
val refuse_slips : names:string list -> structure -> unit
