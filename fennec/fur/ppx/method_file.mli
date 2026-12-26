(** A file of web/methods/, [web/methods/add_note.ml]: what components may do or ask on the server.

    {[
      let access = signed_in                                                      (* who may *)
      let call ~(text : string) me : Note.t = Note.create { Note.id = ""; author = me; text }
      let optimistic ~text = Note.create { Note.id = ""; author = ""; text }      (* what the page shows meanwhile *)
    ]}

    In a component it is [Add_note.call ~text], and nothing of [access] and [call] is in the browser. *)

open Ppxlib

(** The part of [Pulse.method_] that is the server's. *)
val by_hand : Fur_ppx_rules.For_the_server.part

val lower : structure -> structure

(** {1 For a publication, too} *)

(** The one item of this name, if there is one. *)
val one : string -> structure -> (structure_item * value_binding) option

val needs : string -> that:string -> structure -> structure_item * value_binding
val access : what:string -> structure -> structure_item * value_binding
