(** The address of a client, of IPv4 or IPv6: which rules it falls under, and whom a limit counts.

    {[
      let office = Ip.within (List.map Ip.range [ "203.0.113.0/24"; "2001:db8:7::/48" ]) in
      office "203.0.113.9"                 (* true *)
      Ip.counts_as "2001:db8:1:2:3:4:5:6"  (* "2001:db8:1:2::/64" *)
    ]} *)

(** Addresses that begin with the same bits. *)
type range

(** ["203.0.113.7"] and ["2001:db8::1"] are one address, ["10.0.0.0/8"] and ["2001:db8::/32"] are many. A range has addresses of its
    own family only: all there are is ["0.0.0.0/0"] and ["::/0"].
    @raise Invalid_argument for anything else, with a sentence that says so *)
val range : string -> range

(** Whether an address is in one of them, however it is written. What is no address is in none. *)
val within : range list -> string -> bool

(** Whom a limit by address counts. For IPv4 that is the address. With IPv6 every connection has at least 2^64 addresses and may take
    another one for each request, so there it is the network, the first 64 bits: whoever counts single addresses limits nobody. *)
val counts_as : string -> string

(** Whether it is an address of the internet, and not one that means a network of one's own, this machine, a cloud's own services
    ([169.254.169.254]) or nobody: for calls to where a user says ([Https_client.request ~public:true]). *)
val is_public : Eio.Net.Ipaddr.v4v6 -> bool

(** An IPv4 client that came over a socket for both families has [::ffff:203.0.113.7]; this is [203.0.113.7]. *)
val plain : Eio.Net.Ipaddr.v4v6 -> Eio.Net.Ipaddr.v4v6

(** As it is written in a log. *)
val to_string : Eio.Net.Ipaddr.v4v6 -> string
