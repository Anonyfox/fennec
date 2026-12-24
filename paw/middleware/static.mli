(** Static file serving for a web root — disk (dev) or an embedded byte map
    (prod). Path-traversal-safe, with MIME, strong ETag + conditional 304, Range
    (206/416), Cache-Control, and a symlink-escape (realpath) guard for disk mode.

    Drop {!make} into an endpoint pipeline; it answers asset requests and declines
    the rest (so pages / 404 follow). The app-facing wrapper is [Fennec.static]:
    {[
      let pipeline = [ Fennec.static ~name:"webroot" ~assets:Assets.lookup ]
    ]}
    which picks {!Dir} in dev and {!Embedded} in prod for you. Direct use:
    {[
      let paw = Static.make (Static.Dir "public") in
      let prod = Static.make (Static.Embedded ("webroot", Assets.lookup))
    ]} *)

(** Re-exports {!Http} for use in the static handler's type signatures. *)
module H = Http

(** A web root.
    - [Dir path]: read from disk; results cached by mtime+size; symlinks that
      resolve outside [path] are refused, and a name has to be written as on the disk, also where
      the system would find it in other letters.
    - [Embedded (name, lookup)]: a path → bytes function baked into the binary. [name]
      identifies the bundle so distinct embedded sources don't share cache entries.

    Served files are cached (bytes + a precomputed strong ETag) so the read/hash happens
    once; the cache is domain-safe and LRU-bounded by total body bytes. *)
type source = Dir of string | Embedded of string * (string -> string option)

(** The file below a web root that a path asks for, ["index.html"] for ["/"]: the names in it are read, so ["/a%20fox.svg"]
    is ["a fox.svg"]. [None] if no file can be named so: a slash, a NUL or another control byte behind an escape. *)
val key : string -> string option

(** Build a response for [req] against [src]. [None] means "no such asset" (caller falls
    through to pages / 404). Without [cache_control] the
    default is content-aware — HTML revalidates ([no-cache], cheap via ETag/304, so deploys
    are seen at once) while other assets get [public, max-age=3600]; an explicit
    [cache_control] applies to every type. *)
val respond : ?cache_control:string -> source -> H.request -> H.response option

(** A request → optional-response function (the raw form, wrapped by {!make}). *)
val handler : ?cache_control:string -> source -> H.request -> H.response option

(** The static paw for a web root: answers when the path matches an asset, else declines
    (so pages / 404 follow). Drop it into an endpoint pipeline. *)
val make : ?cache_control:string -> source -> Pipeline.t
