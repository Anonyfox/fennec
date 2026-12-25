(** What of a file the browser does not get. A file with components is compiled twice, once for each side, and these are the
    server's:

    {[
      Data.local       NAME ~fallback FETCHER
      Data.model_local MODEL NAME ~fallback FETCHER
    ]}

    In the browser the first is [Data.local_client], which has what the page brought along and asks the server from then on.
    {!Browser_copy} leaves the fetcher out, and with it all that only it uses. *)

open Ppxlib

(** One more function with an argument that is the server's, by its label: [{ function_ = "method_"; argument = "server"; … }].
    [instead] shows the way to write the call to whoever wrote it so that nobody can tell that argument. *)
type part = { function_ : string; argument : string; instead : string }

(** Marks an expression as the server's alone. *)
val only : expression -> expression

(** Whether the expression calls this function. *)
val calls : part -> expression -> bool

(** The browser's copy; [always] and [others] are those of {!Browser_copy.make}. *)
val leave_out : parts:part list -> always:string list -> others:[ `Stays | `Leaves ] -> structure -> structure

(** [web/apps/<app>/main.mlx] names the document around the app, its [template], which the server alone writes. The browser
    gets an empty one. *)
val shell : structure -> structure
