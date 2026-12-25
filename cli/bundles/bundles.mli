(** The JavaScript and the CSS that the pages of an app load, as rules for dune. Each app has a bundle of its own, so no page loads
    what belongs to another. A new folder in [web/apps] or file in [web/handlers] is all it takes for one more.

    Both write a [dune.inc], for a [dynamic_include].
    @raise Failure for an app that has the name of the islands' bundle. *)

(** For each app in [apps]: [NAME.bc.js] of its library for the browser, unless it is static; [NAME.css] of its [main.css] or
    [main.scss]; [NAME.vendor.js] of its [scripts/main.ts] or [.js]. And one bundle of all islands among the components beside
    [apps], of the library [components]. [web] is where the folder [web] is in the project. *)
val of_apps : ?components:string -> apps:string -> web:string -> into:string -> unit -> unit

(** For each handler that shows a page, which is one with a [let load]: a form is the server's alone. [library] has them for the
    browser. *)
val of_handlers : folder:string -> library:string -> into:string -> unit
