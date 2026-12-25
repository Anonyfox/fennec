(** Per-suite isolated instance allocation — deterministic, collision-free port blocks so
    stateful suites run in parallel without sharing a server (or, later, a database). *)

(** Everything needed to boot and run one isolated suite: its port, its target URL, and the
    env blocks to pass to the server and the suite runner respectively. *)
type t = {
  suite : string;                       (** the suite (executable) name *)
  port : int;                           (** the instance's gateway/base port *)
  url : string;                         (** [http://localhost:<port>] — the suite's target *)
  server_env : (string * string) list;  (** env to spawn the app instance (port, livereload off) *)
  suite_env : (string * string) list;   (** env to run the suite ([HUNT_URL]) *)
}

(** hunt's variable for the command a failure tells the reader to run *)
val rerun_env : string

(** The per-suite port stride (block size). Headroom for the dev gateway + endpoint ports. *)
val stride : int

(** Allocate one isolated instance per suite — suite [i] at [base + i*stride], where a block that is not [free] is left
    out. Collision-free, and with the same blocks free it yields the same ports. [free] is asked once of each. *)
val allocate : ?cut:string -> ?free:(int -> bool) -> base:int -> string list -> t list

(** [suite_env_with_endpoints inst pairs] — [inst]'s {!suite_env} extended with the endpoint map
    ([HUNT_ENDPOINTS]) captured at boot (the app's [fennec:urls] report), so a suite can
    address endpoints by name. Empty [pairs] leaves the env untouched. *)
val suite_env_with_endpoints : t -> (string * string) list -> (string * string) list
