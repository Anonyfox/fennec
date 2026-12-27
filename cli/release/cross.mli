(** [fennec release --target linux/amd64]: OCaml has no cross-compiler that is kept up, so the app is built in a container that is the platform, by [fennec release] in there.
    That reaches Linux. A Mac makes its own program, without this. *)

(** A build target. [os] is always ["linux"] on the Docker path; [arch] is ["amd64"] | ["arm64"]. *)
type platform = {
  os : string;
  arch : string;
}

(** [slug p] is the [os-arch] form used as the per-target output directory under [./dist] (["linux-amd64"]). *)
val slug : platform -> string

(** [docker_platform p] is the [os/arch] form buildx expects (["linux/amd64"]). *)
val docker_platform : platform -> string

(** Where a cross build sends its result. *)
type output =
  | To_dir of string  (** extract the stripped binary into this directory (one per target) *)
  | To_image of string  (** an image with the program and nothing beside it, under this tag *)
  | What_it_says of string  (** a file for each of {!words} with what the program answers *)

val words : string list

(** The default build image: a self-contained [ocaml/opam] base the generated Dockerfile installs the
    rest of the toolchain into. Override with [--build-image] (e.g. a pre-baked image) for speed. *)
val default_base : string

(** [parse_targets specs] parses target strings — each may be comma-separated, e.g.
    ["linux/amd64,linux/arm64"] — into a deduped {!platform} list, or an actionable error. Only
    Docker-reachable Linux targets are accepted; [darwin/*] and [windows/*] return an error that points
    at a native host / CI matrix. *)
val parse_targets : string list -> (platform list, string) result

(** [docker_available ()] is [Ok ()] when [docker buildx] is usable, else an actionable error. *)
val docker_available : unit -> (unit, string) result

val build_dockerfile : base:string -> folder:string -> name:string -> string
(** For the app in this folder of the project. Every {!output} is a stage of it. *)

(** [buildx_command ~platform ~dockerfile ~context ~output] is the [docker buildx build …] shell command
    that builds [dockerfile] for [platform] over the build [context] and emits per [output]. *)
val buildx_command : platform:platform -> dockerfile:string -> context:string -> output:output -> string
