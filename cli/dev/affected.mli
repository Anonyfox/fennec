(** Which surface a build's changed files touch — backend, web app(s), component(s), route(s), styles,
    assets, config, or test(s) — inferred purely from the trigger phrases {!Dune_watch} reports. The dev
    loop attaches it to every verdict, so an agent learns the blast radius of its edit without
    re-deriving it. Pure and total: an unknown path classifies as nothing, never an error. *)

type t = {
  paths : string list;       (** the changed paths, deduplicated, in trigger order *)
  components : string list;  (** component names under [web/components/] *)
  apps : string list;        (** app names under [web/apps/<app>/] *)
  routes : string list;      (** route modules inside an app *)
  styles : bool;             (** a stylesheet changed *)
  assets : bool;             (** a static asset changed *)
  tests : string list;       (** test files / test dune stanzas *)
  backend : bool;            (** the server was rebuilt (passed by the caller) *)
  config : bool;             (** a dune / dune-project / opam file changed *)
}

val classify : ?backend:bool -> string list -> t
(** [classify triggers] from dune's trigger phrases (["<path> changed"]). [~backend] marks a server
    rebuild, which no path alone reveals. *)

val short : t -> string
(** One compact clause for a verdict line, e.g. ["backend; component nav"]; [""] for nothing. *)
