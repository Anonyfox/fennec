open Ppxlib
open Burrow_ppx_rules

let _ = Model.deriver_model

(* The verbs stand on the module itself: [find] and [project] read what the page has, or what it is rendered with, and the others go to the database
   through [Coll_writer], which the server fills when it starts. *)
let expand ~loc tds name =
  Collection.expand ~loc tds name
  @ [
      [%stri let find ?where ?sort ?skip ?limit () = Fennec_pulse_live_client.Ddp_client.find_c (Fennec_pulse_live_client.Ddp_client.default ()) collection ?where ?sort ?skip ?limit ()];
      [%stri let project p ?where ?sort ?skip ?limit () = Fennec_pulse_live_client.Ddp_client.find_p (Fennec_pulse_live_client.Ddp_client.default ()) collection p ?where ?sort ?skip ?limit ()];
      [%stri let query ?where ?sort ?limit ?total () = Fennec_pulse_live_client.Rows.of_ collection ?where ?sort ?limit ?total ()];
      [%stri let create v = Fennec_pulse_live_client.Coll_writer.create collection v];
      [%stri let save v = Fennec_pulse_live_client.Coll_writer.save collection v];
      [%stri let delete v = Fennec_pulse_live_client.Coll_writer.delete collection v];
      [%stri let find_one ?sort sel = Fennec_pulse_live_client.Coll_writer.find_one collection ?sort sel];
      [%stri let where ?sort ?skip ?limit sel = Fennec_pulse_live_client.Coll_writer.where collection ?sort ?skip ?limit sel];
      [%stri let all ?sort ?skip ?limit () = Fennec_pulse_live_client.Coll_writer.all collection ?sort ?skip ?limit ()];
      [%stri let count sel = Fennec_pulse_live_client.Coll_writer.count collection sel];
    ]

(** [type t = { id : string; text : string; at : float } [@@deriving collection ~name:"notes"]] turns a
    plain record into a database collection (a model, Meteor's [new Mongo.Collection]): codec, typed
    field handles, validation from the field attributes, and the verbs on the module — [create], [save],
    [delete], [find_one], [where], [all], [count] on the server, the reactive [find] / [project] in
    the browser, and [query], which a publication watches. One file per collection in collections/. *)
let deriver = Collection.deriver expand
