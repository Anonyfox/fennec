(** The document around the pages of an app: the framework's, so that no app has one. What an app says of it is said in its outermost layout or
    in any page, with [Head]: the language, the title, the colour of the browser's bar, whether search engines may have it. *)

(** @param icons those of [public/]: ["favicon.svg"], ["favicon.ico"], ["apple-touch-icon.png"]
    @param sheet the address of the stylesheet
    @param script the address of a script that the app has beside its own *)
val around : ?icons:string list -> ?sheet:string -> ?script:string -> Fur.Doc.ctx -> Fur.vnode
