(** What a connection is encrypted with, in the order in which this machine wants it.

    {[ Tls.Config.server ~ciphers:Tls_ciphers.ours ~certificates () ]} *)

(** The ones that the library takes by itself, none more and none less: they are all safe, but some cost many times as much as
    others. The server decides, and takes the first of these that its client knows, too. *)
val ours : Tls.Ciphersuite.ciphersuite list
