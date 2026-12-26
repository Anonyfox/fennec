(** A [.ml] file of an app is an address for machines: JSON, a feed, a download, a webhook. It says what happens for a method of HTTP,
    [let get ~conn () = Conn.json conn …], [let delete ~id ~conn key = …]; what is labelled is a part of the address or the connection, and the plain argument is
    what [access] has proved. The comment for the docs above such a function is what an API says of it. [let get = Paw.Sitemap.serve pages] is fine as well. *)

open Ppxlib

(** What such a file answers to: [get], [post] and so on. *)
val methods : string list

(** With [serve], what it answers. *)
val lower : at:string list -> structure -> structure
