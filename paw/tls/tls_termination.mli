(** Server-side TLS termination — load a certificate + key into a config that {!Server.run} (and
    {!Fennec.serve}) can terminate HTTPS with, in-process (no reverse proxy). The TLS RNG is installed
    on first use.

    A BYO certificate is loaded once into a {!t} the server terminates HTTPS with:
    {[
      let tls = Tls_termination.of_files ~cert:"fullchain.pem" ~key:"privkey.pem"
    ]}
    For SNI across several tenants, build one config from many chains:
    {[
      let tls =
        Tls_termination.server_of_chains
          [ Tls_termination.chain_of_pem ~cert ~key; (* … *) ]
    ]} *)

(** A loaded server TLS configuration (a {!Tls.Config.server}). *)
type t = Tls.Config.server

(** A certificate chain + its private key — the unit mirage-tls selects among by SNI. *)
type chain = X509.Certificate.t list * X509.Private_key.t

(** [chain_of_pem ~cert ~key] decodes a PEM chain + key into a {!chain} (for a multi-cert server). *)
val chain_of_pem : cert:string -> key:string -> chain

(** [server_of_chains chains] presents one chain, or SNI-selects among many (the first is the
    fallback for a client sending no / an unmatched SNI). *)
val server_of_chains : chain list -> t

(** [of_files ~cert ~key] loads a PEM certificate chain and private key from the given file paths. A key on a curve, such as
    [openssl ecparam -name prime256v1 -genkey] makes, costs the server much less for each new connection than one of RSA, and every
    client of today knows it.
    @raise Failure on a malformed certificate, key, or configuration. *)
val of_files : cert:string -> key:string -> t

(** [of_pem ~cert ~key] is {!of_files} from in-memory PEM strings. *)
val of_pem : cert:string -> key:string -> t

(** [of_file_pairs [(cert, key); …]] loads several PEM cert+key file pairs into one SNI-selecting
    config — per-domain BYO certificates in a single {!Server.run} / {!Fennec.serve} [~tls]. mirage-tls
    picks the cert by the SNI host against each cert's SANs (the first pair is the fallback for an
    unknown SNI).
    @raise Failure on a malformed certificate, key, or configuration. *)
val of_file_pairs : (string * string) list -> t

(** [self_signed ?hosts ()] builds a throwaway in-memory self-signed certificate covering [hosts]
    (default [["localhost"]]) — for OPT-IN local HTTPS in DEVELOPMENT only. {!Fennec.serve} uses it
    automatically when [FENNEC_DEV_TLS] is set in a dev run with no [~tls]/[~acme], so a developer can
    exercise the HTTPS path (Secure cookies, HSTS, redirects, SNI) on [https://localhost] with zero
    cert wrangling. It chains to no trusted CA, so browsers warn — expected, and never used in
    production.
    @raise Failure if certificate generation fails. *)
val self_signed : ?hosts:string list -> unit -> t
