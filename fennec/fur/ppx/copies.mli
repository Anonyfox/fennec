(** The preprocessor of an app, started once for all saves of a [fennec dev]: [ppx.exe -copies -nothing -nothing …] waits and answers each call with a copy of itself, see {!Fur_copies}.
    Its start takes thirty milliseconds, and its work five.

    A call is [ppx.exe] with its own words, of which there may be as many as there is [-nothing], or [ocamldep -modules -impl FILE], since what that needs is in here as well.
    With [FENNEC_NAMES] a call of the first kind writes into that file what the second would print of what it has made. *)
