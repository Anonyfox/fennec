(** The browser's copy of a file that has a part for the server.

    [web/] is compiled twice, once for the server and once for the browser. A method's body, a handler's [load] and the
    fetcher of a [Data.local] are the server's alone, and so is everything that only they use: a key, a helper, a module
    beside them. Here they are left out of the browser's copy. It goes by names and their scope, and where it cannot tell
    whose something is, the build stops: an error is better than a secret in a bundle.

    {[
      (* web/components/weather.mlx *)
      let key = "sk-secret"                                                        (* left out: only the fetcher uses it *)
      let degrees t = string_of_int t ^ "°"                                        (* stays: the view uses it *)
      let now = Data.local "weather" ~fallback:"…" (Data.Server_only.fn (fun () -> degrees (ask key)))
      let view = <p>{Data.value now} {degrees 0}</p>
    ]}

    In the place of a binding that is left out stands one of the type [only_on_the_server], so that another file of the
    browser's that names it is told by the type error what is the matter. *)

open Ppxlib

(** [make ~always ~others file], where {!Names.servers} marks what is the server's. The bindings called [always] stay in
    any case. [others] says what becomes of one that nobody names in the file: beside a component it [`Stays], since
    another file may use it, and beside a method or a handler it [`Leaves]. A component without a mark comes back as it is. *)
val make : always:string list -> others:[ `Stays | `Leaves ] -> structure -> structure
