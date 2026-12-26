(** An endpoint with apps of [web/apps/], and with all that such a one always has, see {!Fennec.endpoint}. *)

val make :
  ?hosts:string list -> ?around:Paw.t list -> ?also:(string * string) list -> ?moved:(string * string) list -> ?pwa:Fennec_pwa.t -> string -> Web_app.t list -> Paw.Endpoint.t
