(** The deploy contract — what [fennec release] prints once the artifact is staged, plus an optional
    runtime Dockerfile. The staged binary is {e production by default} (Fennec keys dev/prod off the
    native-vs-bytecode build, not an env var; see {!Paw.Setting.is_dev}), so the contract is just what it
    reads from its environment, the app's own settings first; the program says that itself.
    Surfacing it is half the point of the command: the binary is the easy part. *)

(** [human_size bytes] is a compact size like ["44.1 MB"] / ["9.5 KB"] / ["512 B"]. *)
val human_size : int -> string

(** [render ~path ~bytes ~embedded ~settings] is the staged-artifact summary + a ready-to-paste run line + what the program itself says
    about its [settings]. [embedded] is [Some n] (a web app, [n] files baked in) or [None] (API/SSR-only). *)
val render : path:string -> bytes:int -> embedded:int option -> settings:string -> string

(** [dockerfile ~name ~bin] is a runtime Dockerfile that copies the staged binary [bin] (a path relative
    to the Docker build context / project root; a leading ["./"] is dropped) and runs it. Documents the
    cross-OS caveat — the binary must be built for the image's platform. *)
val dockerfile : name:string -> bin:string -> string
