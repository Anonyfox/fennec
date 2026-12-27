(** What livereload does in a page: see {!Livereload}.

    {[ let page = Livereload_page.inject_html ~state:"7" "<html><body>Hello</body></html>" ]} *)

(** The path of its websocket. *)
val endpoint : string

(** The script, in its element. [state] names what the page shows: a server that greets with another one makes it load again. *)
val script_tag : state:string -> string

(** The page with the script that keeps that open, before its last [</body>] or at its end. *)
val inject_html : state:string -> string -> string
