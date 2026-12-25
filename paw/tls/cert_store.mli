(** Where automatic HTTPS ({!Acme}) keeps its account with the authority and the certificates that it got. It has to outlive the
    server: whoever begins with an empty one at each start orders new certificates each time, and an authority gives only a few for
    the same name in a week.

    {!file} is right wherever a folder stays: on a machine of your own, or on a volume of a container. For several servers without a
    folder in common, make one of these over what they do share: a secret of Kubernetes, S3, a database.

    {[
      let acme = Acme.auto ~store:(Cert_store.file ~dir:"/var/lib/app/certificates") ()
    ]} *)

(** A place for texts, each with a key. *)
type t = {
  get : string -> string option;  (** what was put last with this key *)
  put : string -> string -> unit;  (** all of it is there or nothing, and nobody else can read it: there are private keys among this *)
  delete : string -> unit;  (** nothing happens when it is not there *)
  with_lease : string -> (unit -> unit) -> bool;
      (** [with_lease key f] is [true] once it has run [f], and [false] at once when somebody else has the lease with this key, in this
          process or in another one, so that of several servers only one orders. It has to end when its holder dies: one that stays
          keeps everybody from ordering, for ever. *)
}

(** Files in this folder, which is made with the first of them, for their owner alone to read. Servers that share the folder also
    share the certificates. *)
val file : dir:string -> t

(** Nothing outlives the process. For tests. *)
val memory : unit -> t
