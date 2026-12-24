(** The path of an address, and how each of its names is written.

    The same path can be written in many ways: [//admin/users], [/admin/./users/], [/%61dmin/users] all mean
    [/admin/users]. If a rule reads one of them otherwise than the route behind it, whoever writes it so passes the rule
    by. So there is one form, {!plain}, which a server makes once of each request that comes in, and the router of the
    pages in a browser of its address: two paths are the same if these two strings are.

    {[
      Paw_path.plain "//admin/./users/%35/" = "/admin/users/5"
      Paw_path.covers "/admin" "/admin/users/5" && not (Paw_path.covers "/admin" "/administrator")
    ]} *)

(** The one form of a path: it begins with a slash and ends with none but in ["/"], no name in it is empty, ["."] and
    [".."] are resolved as a browser does, and of each name only those bytes are escaped that cannot stand there, with
    capital letters. An escaped slash ([%2F]) belongs to the name that it is in and stays escaped. Nearly every path has this
    form already: it costs a look at each byte then, and nothing is allocated. *)
val plain : string -> string

(** [covers above path]: whether [path] is [above] or a path below it, both plain. ["/admin"] covers ["/admin"] and
    ["/admin/users"], not ["/administrator"]; ["/"] covers all. *)
val covers : string -> string -> bool

(** The names of a plain path, as they are written in it. *)
val split : string -> string list

(** The names of a plain path, as they are meant; the bytes need not be a text, see {!utf_8}.
    {[ Paw_path.names "/tags/AC%2FDC" = [ "tags"; "AC/DC" ] ]} *)
val names : string -> string list

(** The plain path of these names. One that is no name ({!is_name}) is left out.
    {[ Paw_path.of_names [ "tags"; "AC/DC" ] = "/tags/AC%2FDC" ]} *)
val of_names : string list -> string

(** Whether a path can have such a name: not an empty one, and not ["."] or [".."], which mean a step also when they are
    escaped. *)
val is_name : string -> bool

(** Escape all of a text but letters without accents, digits, [-], [.], [_] and [~]: a name in a path, or a value in a
    query. {[ "/tags/" ^ Paw_path.encode "AC/DC" = "/tags/AC%2FDC" ]} *)
val encode : string -> string

(** A whole address, with those bytes escaped that no address can have, as a browser does before it asks:
    ["/tags/gr\195\188n?q=a b"] becomes ["/tags/gr%C3%BCn?q=a%20b"]. What is escaped already stays so, and so does what means
    something in an address ([/], [?], [#], [&]): a name that may have one of these goes through {!encode} first. *)
val address : string -> string

(** Read escapes; what is none stays as it is. In forms and queries a plus means a space, [~plus:' ']. The bytes that
    come out need not be a text, see {!utf_8}. *)
val decode : ?plus:char -> string -> string

(** The text itself if it is one, and U+FFFD in place of bytes that are no letter: what a browser makes of them. *)
val utf_8 : string -> string
