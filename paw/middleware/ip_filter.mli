(** Allow or deny a request by client IP — lock an admin/internal endpoint to known networks, or pin a
    webhook to its sender's ranges. Rules are addresses ([203.0.113.7], [::1]) or ranges of them
    ([10.0.0.0/8], [2001:db8::/32]), see {!Ip.range}; one that is neither raises [Invalid_argument] when
    the paw is made. Reads {!Conn.remote_ip}, so mount {!Trusted_proxy} first to filter the real client
    behind a reverse proxy.

    {[ admin |> Endpoint.use (Ip_filter.allow [ "10.0.0.0/8"; "203.0.113.7" ]) |> … ]} *)

(** Pass only clients matching one of [ips]; everything else (and an unknown peer IP) gets [403]. *)
val allow : string list -> Pipeline.t

(** Block clients matching one of [ips] with [403]; everything else (and an unknown peer IP) passes. *)
val deny : string list -> Pipeline.t
