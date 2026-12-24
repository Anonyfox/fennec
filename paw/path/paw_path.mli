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

(** Escape all of a text but letters without accents, digits, [-], [.], [_] and [~]: a name in a path, or a value in a
    query. {[ "/tags/" ^ Paw_path.encode "AC/DC" = "/tags/AC%2FDC" ]} *)
val encode : string -> string

(** Read escapes; what is none stays as it is. In forms and queries a plus means a space, [~plus:' ']. The bytes that
    come out need not be a text, see {!utf_8}. *)
val decode : ?plus:char -> string -> string

(** The text itself if it is one, and U+FFFD in place of bytes that are no letter: what a browser makes of them. *)
val utf_8 : string -> string
