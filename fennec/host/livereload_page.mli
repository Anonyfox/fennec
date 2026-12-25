(** What livereload does in a page: see {!Livereload}.

    {[ let page = Livereload_page.inject_html "<html><body>Hello</body></html>" ]} *)

(** The path of its websocket. *)
val endpoint : string

(** The script, in its element. *)
val script_tag : string

(** The page with the script that keeps that open, before its last [</body>] or at its end. *)
val inject_html : string -> string
