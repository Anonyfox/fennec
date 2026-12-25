(** Set up HTTPS automatically: certificates of Let's Encrypt, or of another authority that speaks ACME, for the hosts that the
    endpoints name. They are ordered when the server begins, kept, and ordered anew in good time, while it runs.

    {[
      let web = Paw.endpoint ~hosts:[ "example.com"; "www.example.com" ] () in
      Paw.serve ~acme:(Acme.auto ~email:"ops@example.com" ()) [ web ]
    ]}

    Nothing else is needed but that both names lead to this machine, and that it can be reached from the internet at the ports 80 and
    443: the authority looks at port 80 whether it is you who has the name. All others who come there are sent on to https.

    {b What to expect.} The server begins at once. A name that has no certificate yet is not served until one has come, mostly after a
    few seconds, and the log says when that is, or why not and when the next try is. A name that cannot be checked keeps no other
    waiting. In development nothing is ordered and the app has plain HTTP; [FENNEC_ACME=1] orders there too, and [0] nowhere.

    {b How many there can be.} Each name has a certificate of its own, and Let's Encrypt gives fifty in a week for a domain with all
    names below it. Who has more names below one domain than that takes a wildcard, [~hosts:[ "*.example.com" ]] with a [~dns_provider]:
    that is one certificate. Domains of customers do not count together.

    {b Where they are kept} matters: an authority gives the same certificate only a few times in a week, so the folder has to outlive
    the server. A container needs a volume for it. It is [$FENNEC_ACME_DIR], else [fennec/acme] in [$XDG_STATE_HOME] or in
    [~/.local/state]. {!Cert_store} has other places, for several servers that share nothing but a database, say.

    To use it is to agree to the terms of the authority. *)

(** What {!auto} makes, for [Paw.serve ~acme]. *)
type config

(** What sets and removes a TXT record at the provider of your DNS. [name] is the whole one, such as ["_acme-challenge.example.com"].
    [upsert_txt] is to return only when the record can be seen from outside: some providers take a minute for that, and have a way to
    ask. *)
type dns_provider = { upsert_txt : name:string -> value:string -> unit; remove_txt : name:string -> unit }

(** Certificates for the hosts of the endpoints. The environment has the last word: [FENNEC_ACME_EMAIL], [FENNEC_ACME_STAGING].

    {[
      (* a wildcard, which can only be proven through the DNS *)
      Acme.auto ~dns_provider:{ upsert_txt; remove_txt } ()

      (* domains of customers, each when somebody comes for it for the first time *)
      Acme.auto ~on_demand:(fun host -> Customer.has_domain host) ()
    ]}

    @param email whom the authority may write to; it does not need to know
    @param store where all of it is kept
    @param staging Let's Encrypt's authority for trying out. It has no limits to speak of, and nobody trusts its certificates.
    @param domains instead of the hosts of the endpoints
    @param directory another authority, by the address of what it calls its directory
    @param dns_provider with it every name is proven through the DNS, so that nobody has to reach port 80
    @param on_demand says whether a host that no endpoint names may have a certificate, too. It is asked when somebody comes for it,
    and again when it is time for the next one. Say yes only to names that you know: each is an order, and those are limited. *)
val auto :
  ?email:string ->
  ?store:Cert_store.t ->
  ?staging:bool ->
  ?domains:string list ->
  ?directory:string ->
  ?dns_provider:dns_provider ->
  ?on_demand:(string -> bool) ->
  unit ->
  config

(** Where Let's Encrypt says what it has, for [~directory]. *)
val letsencrypt_prod : string

(** The same of its authority for trying out. *)
val letsencrypt_staging : string

(**/**)

(* for {!Https} *)

val domains : config -> string list option
val any_name : config -> bool
val wildcards : config -> bool

(* [Error] when the environment says something that cannot be understood *)
val certificates :
  config -> net:_ Eio.Net.t -> clock:_ Eio.Time.clock -> tell:(string -> unit) -> string list -> (Certificates.t, string) result
