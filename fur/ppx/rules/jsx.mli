(** Elements: [<p class="x">{name}</p>] becomes the call of {!Fur.h} that it stands for, [<Card title=… />] one of {!Fur.comp}.
    An attribute that an element does not have is an error that names those it has. *)

open Ppxlib

(** [lower ~scope ~signals file] does it in all of a file. The elements belong to the styles of [scope]. With [signals], [!s]
    and [s := v] read and write a signal. *)
val lower : scope:string option -> signals:bool -> structure -> structure
