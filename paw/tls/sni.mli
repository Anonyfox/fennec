(** The name that a client wants, from the first thing that it says with TLS: which certificate it gets depends on that, before the
    handshake can begin. Nothing here raises. What cannot be read has no name.

    {[
      let hello = Peer.beginning peer ~whole:Sni.is_whole in
      match Sni.host_of_client_hello hello with
      | Some host -> certificate_for host
      | None -> the_usual_one    (* it does not say *)
    ]} *)

(** The name in this hello, as the client writes it. *)
val host_of_client_hello : string -> string option

(** Whether all of the hello is there, or what has come can be none, because it does not begin like one or says that it is longer than
    TLS allows. A hello often comes in two packets. *)
val is_whole : string -> bool
