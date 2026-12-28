(** The address of a page in each language. A page has one place in the code, [lang_/zodiac/sign_.mlx], and one pattern, [/:lang/zodiac/:sign]; what its parts are
    called in German stands in [texts/de.po], as all that the app says does:

    {v
    msgctxt "address"
    msgid "zodiac"
    msgstr "sternzeichen"

    msgctxt "address"
    msgid "planets/moon"
    msgstr "mond"
    v}

    So [/de/sternzeichen/widder] is [/de/zodiac/aries] for the app. A name that has another part before it, with a slash, is the one of there only, and comes before the
    one that is for everywhere. *)

(** The [msgctxt] of these. *)
val context : string

(** Of one language, with what its files say, escaped as in a path. *)
type names = { said : string -> string option;  (** from the code to the address *) meant : string -> string option  (** and back *) }

(** What an entry has for the two tables. *)
val pair : encode:(string -> string) -> string * string -> (string * string) * (string * string)

(** A whole plain path, whose language stands behind one of these beginnings, [""] or ["/shop"]. One without a language, or in one that has no names, stays as it is. *)

val write : below:string list -> (string -> names option) -> string -> string
val read : below:string list -> (string -> names option) -> string -> string

val before : string -> string -> string option
(** What stands before this language in a path: [""] in [/de/about], ["/shop"] in [/shop/de]. *)

val in_another : below:string -> string -> string -> string -> string
(** A path of the app that says the first of these languages says the second. *)
